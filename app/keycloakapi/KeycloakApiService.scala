package keycloakapi

import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.duration._
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import play.api.libs.json.JsError
import play.api.libs.json.JsResult
import play.api.libs.json.JsSuccess
import play.api.libs.json.JsValue
import play.api.libs.ws.DefaultBodyWritables.writeableOf_urlEncodedSimpleForm
import play.api.libs.ws.WSClient

@Singleton
class KeycloakApiService @Inject() (
    private val config: KeycloakApiConfig,
    private val ws: WSClient,
    private implicit val ctx: ExecutionContext
) {
  private def authUrl =
    s"${config.realm.url}/protocol/openid-connect/token"

  private def usersUrl =
    config.realm.usersUrl

  private def authPayload =
    Map(
      "grant_type"    -> "client_credentials",
      "client_secret" -> config.clientSecret,
      "client_id"     -> config.clientId
    )

  def parseBearerToken(js: JsValue): Future[String] =
    (js \ "access_token").validate[String] match {
      case JsSuccess(value, _) =>
        Future.successful(s"bearer $value")
      case JsError(errors) =>
        Future.failed(new Throwable(errors.mkString(",")))
    }

  def parseKeycloakUser(js: JsValue): JsResult[List[KeycloakUser]] =
    js.validate[List[KeycloakUser]]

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

  private def requestToken(): Future[Token] = {
    val start = Deadline.now
    if (config.clientSecret.isEmpty) Future.failed(new IllegalStateException("Keycloak sync is not configured"))
    else
      ws.url(authUrl).withHttpHeaders("Accept" -> "application/json").post(authPayload).flatMap { response =>
        if (response.status != 200)
          Future.failed(new IllegalStateException(s"Keycloak authentication failed (${response.status})"))
        else {
          val json     = response.json
          val lifetime = (json \ "expires_in").asOpt[Long].getOrElse(0L)
          parseBearerToken(json).map(token => new Token(token, start + (lifetime - 5).max(0L).seconds))
        }
      }
  }

  def authenticate: Future[String] = accessToken().map(_.bearer)

  def fetchUser(campusId: String): Future[JsResult[KeycloakUser]] = {
    def lookup(token: Token, retry: Boolean): Future[JsResult[KeycloakUser]] =
      ws.url(usersUrl)
        .withHttpHeaders("Authorization" -> token.bearer)
        .withQueryStringParameters("username" -> campusId, "exact" -> "true")
        .get()
        .flatMap { response =>
          response.status match {
            case 401 if retry => accessToken(Some(token)).flatMap(lookup(_, retry = false))
            case 200          => Future.successful(takeFirst(parseKeycloakUser(response.json)))
            case code         => Future.failed(new IllegalStateException(s"Keycloak user lookup failed ($code)"))
          }
        }
    accessToken().flatMap(lookup(_, retry = true))
  }

  private def takeFirst(
      users: JsResult[List[KeycloakUser]]
  ): JsResult[KeycloakUser] =
    users.flatMap {
      case h :: Nil => JsSuccess(h)
      case xs       => JsError(s"expect exactly one user, but found ${xs.size}")
    }
}
