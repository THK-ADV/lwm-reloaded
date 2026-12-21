package auth

final case class KeycloakRealm(authServerUrl: String, realm: String, frontendClient: String) {
  val url      = s"${authServerUrl.stripSuffix("/")}/realms/$realm"
  val jwksUrl  = s"$url/protocol/openid-connect/certs"
  val usersUrl = s"${authServerUrl.stripSuffix("/")}/admin/realms/$realm/users"
}
