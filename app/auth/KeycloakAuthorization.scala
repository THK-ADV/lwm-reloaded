package auth

import java.math.BigInteger
import java.security.spec.RSAPublicKeySpec
import java.security.KeyFactory
import java.security.PublicKey
import java.util.Base64
import javax.inject.Inject

import scala.concurrent.duration._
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

  private case class SigningKeys(byId: Map[String, PublicKey], expires: Deadline)

  /** Limits how long a key is accepted after the realm withdrew it. New keys are picked up at once. */
  private val SigningKeyLifetime = 5.minutes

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

  @volatile private var signingKeys = SigningKeys(Map.empty, Deadline.now)

  /** Every request needs the key, so it isn't fetched from Keycloak each time. */
  private def getPublicKey(keyId: Option[String]): Future[PublicKey] = {
    val current = signingKeys
    val cached  = keyId.flatMap(current.byId.get).filter(_ => current.expires.hasTimeLeft())

    cached.fold(
      fetchSigningKeys().flatMap { keys =>
        signingKeys = keys
        asFuture(keyId.flatMap(keys.byId.get), "No matching public key found")
      }
    )(Future.successful)
  }

  private def fetchSigningKeys(): Future[SigningKeys] =
    ws.get(realm.jwksUrl) { json =>
      val certs = (json \ "keys").as[Seq[JsValue]].flatMap(_.asOpt[KeycloakCert])
      SigningKeys(certs.map(cert => cert.kid -> toPublicKey(cert)).toMap, SigningKeyLifetime.fromNow)
    }

  private def toPublicKey(cert: KeycloakCert): PublicKey = {
    val urlDecoder     = Base64.getUrlDecoder
    val modulus        = new BigInteger(1, urlDecoder.decode(cert.n))
    val publicExponent = new BigInteger(1, urlDecoder.decode(cert.e))

    KeyFactory.getInstance("RSA").generatePublic(new RSAPublicKeySpec(modulus, publicExponent))
  }
}
