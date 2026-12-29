package auth

import java.security.interfaces.RSAPublicKey
import java.security.KeyPair
import java.security.KeyPairGenerator
import java.time.Clock
import java.util.concurrent.atomic.AtomicInteger
import java.util.Base64

import scala.concurrent.Future

import database.helper.UserStatus._
import keycloakapi.KeycloakUser
import base.TestBaseDefinition
import org.mockito.Mockito.when
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.mockito.MockitoSugar.mock
import play.api.Configuration
import play.api.Environment
import play.api.Mode
import pdi.jwt.JwtAlgorithm
import pdi.jwt.JwtClaim
import pdi.jwt.JwtHeader
import pdi.jwt.JwtJson
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import play.api.libs.ws.WSClient
import play.api.libs.ws.WSRequest
import play.api.libs.ws.WSResponse
import play.api.test.FakeRequest

final class KeycloakAuthorizationSpec extends AnyWordSpec with TestBaseDefinition {

  private implicit val clock: Clock = Clock.systemUTC()

  private val realm   = KeycloakRealm("https://auth.example.org/auth/", "LWM", "lwm-frontend-dev")
  private val kid     = "key-id"
  private val keyPair = generateKeyPair()

  private val jwks = {
    val key    = keyPair.getPublic.asInstanceOf[RSAPublicKey]
    val encode = (b: BigInt) => Base64.getUrlEncoder.withoutPadding.encodeToString(b.toByteArray.dropWhile(_ == 0))
    val sigKey =
      Json.obj("kid" -> kid, "kty" -> "RSA", "n" -> encode(key.getModulus), "e" -> encode(key.getPublicExponent))

    val encKey = sigKey ++ Json.obj("kid" -> "enc-key", "use" -> "enc")
    Json.obj("keys" -> Json.arr(encKey, sigKey))
  }

  private val requests = new AtomicInteger

  private val ws = {
    val (client, request, response) = (mock[WSClient], mock[WSRequest], mock[WSResponse])
    when(client.url("https://auth.example.org/auth/realms/LWM/protocol/openid-connect/certs")).thenReturn(request)
    when(response.json).thenReturn(jwks)
    when(request.get()).thenAnswer { _ =>
      requests.incrementAndGet()
      Future.successful(response)
    }
    client
  }

  private val auth = new KeycloakAuthorization(realm, ws)

  private val claims = Json.obj(
    "jti"                     -> "token-id",
    "iss"                     -> realm.url,
    "typ"                     -> "Bearer",
    "azp"                     -> realm.frontendClient,
    "given_name"              -> "Max",
    "family_name"             -> "Mustermann",
    "preferred_username"      -> "MMuster",
    "email"                   -> "max@example.org",
    "campus-affiliation-type" -> Json.arr("member", "assistant", "student"),
    "campus-study-program"    -> Json.arr("IFB"),
    "student-id"              -> "01111111"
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

    "select only the deployed frontend client in production" in {
      val config = Configuration("keycloak.authUrl" -> realm.authServerUrl, "keycloak.realm" -> realm.realm)
      val prod   = KeycloakRealm.from(Environment.simple(mode = Mode.Prod), config)
      val dev    = KeycloakRealm.from(Environment.simple(mode = Mode.Dev), config)
      dev shouldBe realm
      val deployed                = new KeycloakAuthorization(prod, ws)
      def request(client: String) = {
        val token = sign(claims ++ Json.obj("azp" -> client))
        deployed.authorized(FakeRequest().withHeaders("Authorization" -> s"Bearer $token"))
      }
      async(request("lwm-frontend-prod"))(_.id shouldBe "token-id")
      async(request("lwm-frontend-dev").failed)(_ shouldBe a[Throwable])
    }

    "verify a valid token and extract its user attributes" in {
      async(authorize(sign(claims))) {
        _ shouldBe UserToken(
          "token-id",
          KeycloakUser("Max", "Mustermann", "max@example.org", "mmuster", StudentStatus, List("IFB"), Some("01111111"))
        )
      }
    }

    "prefer professor then staff over student regardless of order, without requiring student fields" in {
      for (
        (claim, expected) <- List(
          Json.arr("student", "employee", "professor") -> LecturerStatus,
          Json.arr("student", "employee")              -> EmployeeStatus,
          Json.arr(" STAFF ", "student")               -> EmployeeStatus,
          Json.toJson("staff")                         -> EmployeeStatus
        )
      ) {
        val token = claims ++ Json.obj("campus-affiliation-type" -> claim)
        for (payload <- List(token, token - "campus-study-program" - "student-id"))
          async(authorize(sign(payload))) {
            case UserToken(_, profile) =>
              profile.status shouldBe expected
              profile.registrationId shouldBe None
          }
      }
    }

    "accept students with missing study program and exactly one student number" in {
      async(authorize(sign((claims - "campus-study-program") ++ Json.obj("student-id" -> Json.arr("0123"))))) {
        case UserToken(_, profile) =>
          profile.studyPrograms shouldBe empty
          profile.registrationId shouldBe Some("0123")
      }
    }

    "reject tokens which are expired, forged, issued by another realm or not of type bearer" in {
      val tokens = List(
        JwtJson.encode(
          JwtHeader(Some(JwtAlgorithm.RS256), keyId = Some(kid)),
          JwtClaim(claims.toString),
          keyPair.getPrivate
        ),
        sign(claims, expiresIn = -60),
        sign(claims, kid = "enc-key"),
        sign(claims, keyPair = generateKeyPair()),
        sign(claims + ("iss" -> Json.toJson("https://evil.example.org/realms/LWM"))),
        sign(claims + ("typ" -> Json.toJson("Refresh"))),
        sign(claims - "preferred_username"),
        sign(claims ++ Json.obj("preferred_username" -> " ")),
        sign(claims ++ Json.obj("preferred_username" -> " ??? ")),
        sign(claims - "student-id"),
        sign(claims ++ Json.obj("student-id" -> Json.arr("1", "2"))),
        sign(claims ++ Json.obj("campus-affiliation-type" -> Json.arr("member", "assistant"))),
        sign(claims ++ Json.obj("azp" -> "frontend")),
        sign(claims ++ Json.obj("azp" -> "lwm-frontend-prod")),
        sign(claims - "azp"),
        sign((claims - "campus-affiliation-type") ++ Json.obj("status" -> "employee", "systemId" -> "mmuster"))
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

    "take the token from a complete bearer header only, regardless of capitalization" in {
      def token(header: String) = auth.bearerToken(FakeRequest().withHeaders("Authorization" -> header))
      token("bearer RANDOM_hash") shouldBe Some("RANDOM_hash")
      for (header <- List("fake", "bearer", "bearer ")) token(header) shouldBe None
    }
  }
}
