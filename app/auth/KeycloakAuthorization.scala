package auth

import java.math.BigInteger
import java.security.spec.RSAPublicKeySpec
import java.security.KeyFactory
import java.security.PublicKey
import java.util.Base64
import javax.inject.Inject

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

import pdi.jwt.JwtAlgorithm
import pdi.jwt.JwtJson
import pdi.jwt.JwtOptions
import play.api.libs.functional.syntax._
import play.api.libs.json._
import play.api.mvc.Request
import service.Webservice

object KeycloakAuthorization {
  private case class KeycloakCert(kid: String, n: String, e: String)

  private implicit val certReads: Reads[KeycloakCert] = Json.reads[KeycloakCert]

  private implicit val userTokenReads: Reads[UserToken] =
    (__ \ "jti")
      .read[String]
      .and((__ \ "firstName").read[String])
      .and((__ \ "lastName").read[String])
      .and((__ \ "systemId").read[String].map(_.toLowerCase))
      .and((__ \ "campusId").read[String].map(_.toLowerCase))
      .and((__ \ "email").read[String])
      .and((__ \ "status").read[String])
      .and((__ \ "degreeAbbrev").readNullable[String])
      .and((__ \ "registrationId").readNullable[String])(UserToken.apply)
}

class KeycloakAuthorization @Inject() (
    realm: KeycloakRealm,
    ws: Webservice
) extends OAuthAuthorization {

  import KeycloakAuthorization._
  import OAuthAuthorization._

  override def authorized[R](request: Request[R]): Future[VerifiedToken] =
    for {
      token <- asFuture(
        bearerToken(request),
        s"could not find $BearerPrefix Token in $AuthorizationHeader header"
      )
      (header, _, _) <- Future.fromTry(JwtJson.decodeAll(token, JwtOptions(signature = false)))
      key            <- getPublicKey(header.keyId)
      claims         <- Future.fromTry(JwtJson.decodeJson(token, key, JwtAlgorithm.allRSA()))
      verifiedToken  <- extractAttributes(claims)
    } yield verifiedToken

  private def extractAttributes(claims: JsObject): Future[UserToken] = {
    val issuedByRealm = (claims \ "iss").asOpt[String].contains(realm.url)
    val isBearer      = (claims \ "typ").asOpt[String].contains(BearerPrefix)

    asFuture(
      claims.asOpt[UserToken].filter(_ => issuedByRealm && isBearer),
      "Can't build VerifiedToken"
    )
  }

  private def asFuture[A](option: Option[A], message: String): Future[A] =
    option match {
      case Some(s) => Future.successful(s)
      case None    => Future.failed(new Throwable(message))
    }

  private def getPublicKey(keyId: Option[String]): Future[PublicKey] =
    ws.get(realm.jwksUrl) { json =>
      (json \ "keys").as[Seq[JsValue]].flatMap(_.asOpt[KeycloakCert]).find(cert => keyId.contains(cert.kid)) match {
        case Some(cert) =>
          val keyFactory     = KeyFactory.getInstance("RSA")
          val urlDecoder     = Base64.getUrlDecoder
          val modulus        = new BigInteger(1, urlDecoder.decode(cert.n))
          val publicExponent = new BigInteger(1, urlDecoder.decode(cert.e))

          keyFactory.generatePublic(
            new RSAPublicKeySpec(modulus, publicExponent)
          )
        case None =>
          throw new Throwable("No matching public key found")
      }
    }
}
