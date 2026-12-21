package auth

import keycloakapi.KeycloakUser

case class UserToken(id: String, profile: KeycloakUser)
