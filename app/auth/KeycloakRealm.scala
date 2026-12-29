package auth

import play.api.Configuration
import play.api.Environment
import play.api.Mode

final case class KeycloakRealm(authServerUrl: String, realm: String, frontendClient: String) {
  val url      = s"${authServerUrl.stripSuffix("/")}/realms/$realm"
  val jwksUrl  = s"$url/protocol/openid-connect/certs"
  val usersUrl = s"${authServerUrl.stripSuffix("/")}/admin/realms/$realm/users"
}

object KeycloakRealm {
  def from(environment: Environment, config: Configuration): KeycloakRealm =
    KeycloakRealm(
      config.get[String]("keycloak.authUrl"),
      config.get[String]("keycloak.realm"),
      if (environment.mode == Mode.Prod) "lwm-frontend-prod" else "lwm-frontend-dev"
    )
}
