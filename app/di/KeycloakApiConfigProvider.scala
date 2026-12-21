package di

import javax.inject.Inject
import javax.inject.Provider

import auth.KeycloakRealm
import keycloakapi.KeycloakApiConfig
import play.api.Configuration

class KeycloakApiConfigProvider @Inject() (realm: KeycloakRealm, config: Configuration)
    extends Provider[KeycloakApiConfig] {
  override lazy val get = KeycloakApiConfig(
    realm,
    config.get[String]("keycloak.clientId"),
    config.getOptional[String]("keycloak.clientSecret").getOrElse("")
  )
}
