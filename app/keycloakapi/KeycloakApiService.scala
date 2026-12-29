package keycloakapi

import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.duration._
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import play.api.libs.json.JsValue
import play.api.libs.ws.DefaultBodyWritables.writeableOf_urlEncodedSimpleForm
import play.api.libs.ws.WSClient

@Singleton
class KeycloakApiService @Inject() (
    private val config: KeycloakApiConfig,
    private val ws: WSClient,
    private implicit val ctx: ExecutionContext
) {
  private final class Token(val bearer: String, val renewAt: Deadline)
  private var cached = Option.empty[Future[Token]]

  // Share an in-flight renewal. A late 401 from an older token must not evict its replacement.
  private def accessToken(rejected: Option[Token] = None): Future[Token] =
    synchronized {
      cached
        .filter(_.value.forall(_.toOption.exists(t => !rejected.contains(t) && t.renewAt.hasTimeLeft())))
        .getOrElse {
          val pending = requestToken()
          cached = Some(pending)
          pending
        }
    }

  private def requestToken(): Future[Token] =
    if (config.clientSecret.isEmpty) Future.failed(new IllegalStateException("Keycloak sync is not configured"))
    else {
      val start   = Deadline.now
      val payload = Map(
        "grant_type"    -> "client_credentials",
        "client_secret" -> config.clientSecret,
        "client_id"     -> config.clientId
      )
      ws.url(s"${config.realm.url}/protocol/openid-connect/token").post(payload).map { response =>
        if (response.status != 200)
          throw new IllegalStateException(s"Keycloak authentication failed (${response.status})")
        val lifetime = (response.json \ "expires_in").asOpt[Long].getOrElse(0L)
        new Token("bearer " + (response.json \ "access_token").as[String], start + (lifetime - 5).seconds)
      }
    }

  def authenticate: Future[String] = accessToken().map(_.bearer)

  def fetchUser(campusId: String): Future[KeycloakUser] = {
    def lookup(token: Token, retry: Boolean): Future[KeycloakUser] =
      ws.url(config.realm.usersUrl)
        .withHttpHeaders("Authorization" -> token.bearer)
        .withQueryStringParameters("username" -> campusId, "exact" -> "true")
        .get()
        .flatMap { response =>
          response.status match {
            case 401 if retry => accessToken(Some(token)).flatMap(lookup(_, retry = false))
            case 200          => Future.successful(onlyUser(response.json))
            case code         => Future.failed(new IllegalStateException(s"Keycloak user lookup failed ($code)"))
          }
        }
    accessToken().flatMap(lookup(_, retry = true))
  }

  private def onlyUser(json: JsValue): KeycloakUser =
    KeycloakUser.orFail(json.validate[List[KeycloakUser]]) match {
      case user :: Nil => user
      case users       => throw new IllegalArgumentException(s"expect exactly one user, but found ${users.size}")
    }
}
