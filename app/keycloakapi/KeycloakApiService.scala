package keycloakapi

import javax.inject.Inject
import javax.inject.Singleton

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
  private def accessToken(): Future[String] =
    if (config.clientSecret.isEmpty) Future.failed(new IllegalStateException("Keycloak sync is not configured"))
    else {
      val payload = Map(
        "grant_type"    -> "client_credentials",
        "client_secret" -> config.clientSecret,
        "client_id"     -> config.clientId
      )
      ws.url(s"${config.realm.url}/protocol/openid-connect/token").post(payload).map { response =>
        if (response.status != 200)
          throw new IllegalStateException(s"Keycloak authentication failed (${response.status})")
        (response.json \ "access_token").as[String]
      }
    }

  def fetchUser(campusId: String): Future[KeycloakUser] =
    for {
      token    <- accessToken()
      response <- ws
        .url(config.realm.usersUrl)
        .withHttpHeaders("Authorization" -> s"bearer $token")
        .withQueryStringParameters("username" -> campusId, "exact" -> "true")
        .get()
    } yield
      if (response.status == 200) onlyUser(response.json)
      else throw new IllegalStateException(s"Keycloak user lookup failed (${response.status})")

  private def onlyUser(json: JsValue): KeycloakUser =
    KeycloakUser.orFail(json.validate[List[KeycloakUser]]) match {
      case user :: Nil => user
      case users       => throw new IllegalArgumentException(s"expect exactly one user, but found ${users.size}")
    }
}
