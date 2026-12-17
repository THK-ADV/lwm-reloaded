package auth

import java.security.interfaces.RSAPublicKey
import java.security.KeyPair
import java.security.KeyPairGenerator
import java.time.Clock
import java.util.concurrent.atomic.AtomicInteger
import java.util.Base64

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import base.AsyncSpec
import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec
import pdi.jwt.JwtAlgorithm
import pdi.jwt.JwtClaim
import pdi.jwt.JwtHeader
import pdi.jwt.JwtJson
import play.api.inject.DefaultApplicationLifecycle
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import play.api.test.FakeRequest
import service.Webservice

final class KeycloakAuthorizationSpec extends AnyWordSpec with TestBaseDefinition with AsyncSpec {

  private implicit val clock: Clock = Clock.systemUTC()

  private val realm   = KeycloakRealm("https://auth.example.org/auth/", "LWM")
  private val kid     = "key-id"
  private val keyPair = generateKeyPair()

  private val jwks = {
    val key    = keyPair.getPublic.asInstanceOf[RSAPublicKey]
    val encode = (b: BigInt) => Base64.getUrlEncoder.withoutPadding.encodeToString(b.toByteArray.dropWhile(_ == 0))
    val encKey = Json.obj("kid" -> "enc-key", "kty" -> "RSA", "use" -> "enc")
    val sigKey =
      Json.obj("kid" -> kid, "kty" -> "RSA", "n" -> encode(key.getModulus), "e" -> encode(key.getPublicExponent))

    Json.obj("keys" -> Json.arr(encKey, sigKey))
  }

  private val requests = new AtomicInteger

  private val ws = new Webservice(null, new DefaultApplicationLifecycle) {
    override def get[A](url: String)(parse: JsValue => A)(implicit executor: ExecutionContext): Future[A] =
      if (url == "https://auth.example.org/auth/realms/LWM/protocol/openid-connect/certs") {
        requests.incrementAndGet()
        Future(parse(jwks))
      } else Future.failed(new Throwable(s"unexpected url $url"))
  }

  private val auth = new KeycloakAuthorization(realm, ws)

  private val claims = Json.obj(
    "jti"            -> "token-id",
    "iss"            -> realm.url,
    "typ"            -> "Bearer",
    "firstName"      -> "Max",
    "lastName"       -> "Mustermann",
    "systemId"       -> "MMUSTERM",
    "campusId"       -> "MMuster",
    "email"          -> "max@example.org",
    "status"         -> "student",
    "degreeAbbrev"   -> "AI",
    "registrationId" -> "11111111"
  )

  private def generateKeyPair(): KeyPair = {
    val generator = KeyPairGenerator.getInstance("RSA")
    generator.initialize(2048)
    generator.generateKeyPair()
  }

  private def sign(claims: JsValue, keyPair: KeyPair = keyPair, expiresIn: Long = 60, kid: String = kid) =
    JwtJson.encode(
      JwtHeader(Some(JwtAlgorithm.RS256), typ = Some("JWT"), keyId = Some(kid)),
      JwtClaim(claims.toString).expiresIn(expiresIn),
      keyPair.getPrivate
    )

  private def authorize(token: String) =
    auth.authorized(FakeRequest().withHeaders("Authorization" -> s"Bearer $token"))

  "A KeycloakAuthorization" should {

    "verify a valid token and extract its user attributes" in {
      async(authorize(sign(claims))) {
        _ shouldBe UserToken(
          "token-id",
          "Max",
          "Mustermann",
          "mmusterm",
          "mmuster",
          "max@example.org",
          "student",
          Some("AI"),
          Some("11111111")
        )
      }
    }

    "treat degree and registration id as optional" in {
      async(authorize(sign(claims - "degreeAbbrev" - "registrationId"))) {
        case token: UserToken => (token.degreeAbbrev, token.registrationId) shouldBe (None, None)
      }
    }

    "reject tokens which are expired, forged, issued by another realm or not of type bearer" in {
      val tokens = List(
        sign(claims, expiresIn = -60),
        sign(claims, keyPair = generateKeyPair()),
        sign(claims + ("iss" -> Json.toJson("https://evil.example.org/realms/LWM"))),
        sign(claims + ("typ" -> Json.toJson("Refresh"))),
        sign(claims - "systemId")
      )

      tokens.foreach(token => authorize(token).failed.futureValue shouldBe a[Throwable])
    }

    "fetch the signing keys once, but again for an unknown key" in {
      async(authorize(sign(claims)))(_ => ())
      val fetched = requests.get

      async(authorize(sign(claims)))(_ => ())
      requests.get shouldBe fetched

      authorize(sign(claims, kid = "rotated")).failed.futureValue shouldBe a[Throwable]
      requests.get shouldBe fetched + 1
    }

    "reject requests without bearer token" in {
      auth.authorized(FakeRequest()).failed.futureValue shouldBe a[Throwable]
    }
  }
}
