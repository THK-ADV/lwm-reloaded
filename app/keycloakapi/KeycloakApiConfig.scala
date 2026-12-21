package keycloakapi

import auth.KeycloakRealm

case class KeycloakApiConfig(realm: KeycloakRealm, clientId: String, clientSecret: String)
