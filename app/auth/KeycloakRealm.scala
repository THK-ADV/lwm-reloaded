package auth

import play.api.libs.functional.syntax._
import play.api.libs.json.__
import play.api.libs.json.Reads

final case class KeycloakRealm(authServerUrl: String, realm: String) {
  val url     = s"${authServerUrl.stripSuffix("/")}/realms/$realm"
  val jwksUrl = s"$url/protocol/openid-connect/certs"
}

object KeycloakRealm {
  implicit val reads: Reads[KeycloakRealm] =
    (__ \ "auth-server-url").read[String].and((__ \ "realm").read[String])(KeycloakRealm.apply)
}
