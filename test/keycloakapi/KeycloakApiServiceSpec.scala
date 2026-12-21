package keycloakapi

import base.AsyncSpec
import auth.KeycloakRealm
import database.helper.UserStatus._
import base.FileSpec
import base.LwmFakeApplication
import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.libs.json.JsError
import play.api.libs.json.JsResult
import play.api.libs.json.JsSuccess
import play.api.libs.json.Json
import play.api.libs.ws.WSClient
import play.api.mvc.Results._
import play.api.routing.sird._
import play.core.server.Server

class KeycloakApiServiceSpec
    extends AnyWordSpec
    with TestBaseDefinition
    with GuiceOneAppPerSuite
    with LwmFakeApplication
    with AsyncSpec
    with FileSpec {

  private val service = app.injector.instanceOf(classOf[KeycloakApiService])

  private def withKeycloak(test: KeycloakApiService => Unit): Unit =
    withTokenCounter((service, _) => test(service))

  private def withTokenCounter(test: (KeycloakApiService, java.util.concurrent.atomic.AtomicInteger) => Unit): Unit =
    withTokenLifetime(60)(test)

  private def withTokenLifetime(
      seconds: Int
  )(test: (KeycloakApiService, java.util.concurrent.atomic.AtomicInteger) => Unit): Unit = {
    val requests = new java.util.concurrent.atomic.AtomicInteger
    val token    = Json.parse(readTestResourceFile("bearer_token.json"))
    val bearer   = "bearer " + (token \ "access_token").as[String]
    Server.withRouterFromComponents(
      play.core.server.ServerConfig(mode = play.api.Mode.Test, address = "127.0.0.1", port = Some(0))
    ) { components =>
      import components.defaultActionBuilder
      {
        case POST(p"/auth/realms/test/protocol/openid-connect/token") =>
          defaultActionBuilder { request =>
            val expected = Map(
              "client_id"     -> Seq("lwm-backend"),
              "client_secret" -> Seq("secret"),
              "grant_type"    -> Seq("client_credentials")
            )
            if (request.body.asFormUrlEncoded.contains(expected)) {
              requests.incrementAndGet()
              Ok(token.as[play.api.libs.json.JsObject] ++ Json.obj("expires_in" -> seconds))
            } else Unauthorized
          }
        case GET(p"/auth/admin/realms/test/users" ? q"username=$name") =>
          defaultActionBuilder { request =>
            if (
              !request.headers.get("Authorization").contains(bearer) || !request
                .getQueryString("exact")
                .contains("true")
            ) Unauthorized
            else
              name match {
                case "reject"                       => Unauthorized
                case "renew" if requests.get() == 1 => Unauthorized
                case "avram" | "renew"              => Ok(Json.parse(readTestResourceFile("keycloak_student.json")))
                case "lwmadmin"                     => Ok(Json.parse(readTestResourceFile("keycloak_employee.json")))
                case _                              => Ok(Json.arr())
              }
          }
      }
    } { port =>
      val config = KeycloakApiConfig(
        KeycloakRealm(s"http://127.0.0.1:$port/auth", "test", "lwm-frontend-dev"),
        "lwm-backend",
        "secret"
      )
      test(
        new KeycloakApiService(config, app.injector.instanceOf(classOf[WSClient]), app.actorSystem.dispatcher),
        requests
      )
    }
  }

  "A KeycloakApiService" should {

    "fail the optional sync locally when its secret is absent" in {
      async(service.authenticate.failed)(_ shouldBe an[IllegalStateException])
    }

    "parse a bearer token" in {
      val token = Json.parse(readTestResourceFile("bearer_token.json"))
      async(service.parseBearerToken(token))(assertBearerToken)
    }

    "parse a keycloak student" in {
      val studentJson =
        Json.parse(readTestResourceFile("keycloak_student.json"))
      val res   = service.parseKeycloakUser(studentJson)
      val users = getJson(res)
      users.size shouldBe 1

      val student = users.head
      student.status shouldBe StudentStatus
      student.campusId shouldBe "avram"
      student.email shouldBe "foo@foo.com"
      student.lastname shouldBe "Avram"
      student.firstname shouldBe "Robert"
      student.studyPrograms shouldBe List("MIB")
      student.registrationId.value shouldBe "12345678"
    }

    "reject disabled accounts and LDAP records with a matching username" in {
      val account = Json.parse(readTestResourceFile("keycloak_student.json")).as[List[play.api.libs.json.JsObject]].head
      for (patch <- List(Json.obj("enabled" -> false), Json.obj("federationLink" -> "ldap"))) {
        service.parseKeycloakUser(Json.arr(account ++ patch)).isError shouldBe true
      }
    }

    "parse a keycloak employee" in {
      val employeeJson =
        Json.parse(readTestResourceFile("keycloak_employee.json"))
      val res   = service.parseKeycloakUser(employeeJson)
      val users = getJson(res)
      users.size shouldBe 1

      val employee = users.head
      employee.status shouldBe EmployeeStatus
      employee.campusId shouldBe "lwmadmin"
      employee.email shouldBe "uwe.muesse@th-koeln.de"
      employee.lastname shouldBe "Admin"
      employee.firstname shouldBe "LWM2"
      employee.studyPrograms shouldBe empty
      employee.registrationId shouldBe None
    }

    "authenticate to lwm-backend" in withKeycloak { service =>
      async(service.authenticate)(assertBearerToken)
    }

    "share one in-flight authentication and renew once on 401" in withTokenCounter { (service, requests) =>
      import scala.concurrent.ExecutionContext.Implicits.global
      async(scala.concurrent.Future.sequence(List.fill(8)(service.fetchUser("avram")))) { profiles =>
        profiles.forall(_.isSuccess) shouldBe true
        requests.get() shouldBe 1
      }
      async(service.fetchUser("renew"))(_.isSuccess shouldBe true)
      requests.get() shouldBe 2
      async(service.fetchUser("reject").failed)(_.getMessage should include("401"))
      requests.get() shouldBe 3
    }

    "avoid reusing a token near expiry" in withTokenLifetime(1) { (service, requests) =>
      async(service.fetchUser("avram"))(_.isSuccess shouldBe true)
      async(service.fetchUser("avram"))(_.isSuccess shouldBe true)
      requests.get() shouldBe 2
    }

    "fetch a student" in withKeycloak { service =>
      async(service.fetchUser("avram")) { res =>
        val student = getJson(res)

        student.status shouldBe StudentStatus
        student.campusId shouldBe "avram"
        student.email shouldBe "foo@foo.com"
        student.lastname shouldBe "Avram"
        student.firstname shouldBe "Robert"
        student.studyPrograms shouldBe List("MIB")
        student.registrationId.value shouldBe "12345678"
      }
    }

    "fetch an employee" in withKeycloak { service =>
      async(service.fetchUser("lwmadmin")) { res =>
        val employee = getJson(res)

        employee.status shouldBe EmployeeStatus
        employee.email shouldBe "uwe.muesse@th-koeln.de"
        employee.lastname shouldBe "Admin"
        employee.firstname shouldBe "LWM2"
        employee.studyPrograms shouldBe empty
        employee.registrationId shouldBe None
      }
    }
  }

  def getJson[A](json: JsResult[A]): A =
    json match {
      case JsSuccess(value, _) => value
      case JsError(errors)     => fail(s"json parsing failed with error: $errors")
    }

  def assertBearerToken(bearerToken: String) = {
    val Array(bearer, token) = bearerToken.split(" ")
    bearer shouldBe "bearer"
    token.nonEmpty shouldBe true
  }
}
