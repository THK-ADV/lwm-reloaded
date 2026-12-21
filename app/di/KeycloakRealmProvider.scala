package di

import javax.inject.Inject
import javax.inject.Provider
import javax.inject.Singleton

import auth.KeycloakRealm
import play.api.Configuration
import play.api.Environment
import play.api.Mode

@Singleton
class KeycloakRealmProvider @Inject() (environment: Environment, config: Configuration)
    extends Provider[KeycloakRealm] {
  lazy val get = KeycloakRealm(
    config.get[String]("keycloak.authUrl"),
    config.get[String]("keycloak.realm"),
    if (environment.mode == Mode.Prod) "lwm-frontend-prod" else "lwm-frontend-dev"
  )
}
