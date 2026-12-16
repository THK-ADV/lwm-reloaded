package keycloakapi

import java.util.UUID

import base.AsyncSpec
import base.FileSpec
import base.LwmFakeApplication
import base.TestBaseDefinition
import models.Employee
import models.Student
import models.User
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

  private def withKeycloak(test: KeycloakApiService => Unit): Unit = {
    val token  = Json.parse(readTestResourceFile("bearer_token.json"))
    val bearer = "bearer " + (token \ "access_token").as[String]
    Server.withRouterFromComponents(
      play.core.server.ServerConfig(mode = play.api.Mode.Test, address = "127.0.0.1", port = Some(0))
    ) { components =>
      import components.defaultActionBuilder
      {
        case POST(p"/auth/realms/master/protocol/openid-connect/token") =>
          defaultActionBuilder { request =>
            val expected = Map(
              "client_id"     -> Seq("admin-cli"),
              "client_secret" -> Seq("secret"),
              "grant_type"    -> Seq("client_credentials")
            )
            if (request.body.asFormUrlEncoded.contains(expected)) Ok(token) else Unauthorized
          }
        case GET(p"/auth/admin/realms/test/users" ? q"username=$name") =>
          defaultActionBuilder { request =>
            if (!request.headers.get("Authorization").contains(bearer)) Unauthorized
            else
              name match {
                case "ravram"   => Ok(Json.parse(readTestResourceFile("keycloak_student.json")))
                case "lwmadmin" => Ok(Json.parse(readTestResourceFile("keycloak_employee.json")))
                case _          => Ok(Json.arr())
              }
          }
      }
    } { port =>
      val config = KeycloakApiConfig(s"http://127.0.0.1:$port", "test", "admin-cli", "secret")
      test(new KeycloakApiService(config, app.injector.instanceOf(classOf[WSClient]), app.actorSystem.dispatcher))
    }
  }

  "A KeycloakApiService" should {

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
      student.systemId shouldBe "inf001"
      student.campusId shouldBe "avram"
      student.email shouldBe "foo@foo.com"
      student.lastname shouldBe "Avram"
      student.firstname shouldBe "Robert"
      student.degreeAbbrev.value shouldBe "MI"
      student.registrationId.value shouldBe "12345678"
    }

    "parse a keycloak employee" in {
      val employeeJson =
        Json.parse(readTestResourceFile("keycloak_employee.json"))
      val res   = service.parseKeycloakUser(employeeJson)
      val users = getJson(res)
      users.size shouldBe 1

      val employee = users.head
      employee.systemId shouldBe "lwmadmin"
      employee.campusId shouldBe "lwmadmin"
      employee.email shouldBe "uwe.muesse@th-koeln.de"
      employee.lastname shouldBe "Admin"
      employee.firstname shouldBe "LWM2"
      employee.degreeAbbrev shouldBe None
      employee.registrationId shouldBe None
    }

    "authenticate to admin-cli" in withKeycloak { service =>
      async(service.authenticate)(assertBearerToken)
    }

    "fetch a student" in withKeycloak { service =>
      val user: User =
        Student(
          "ravram",
          "avram_",
          "fake",
          "fake",
          "fake",
          "fake",
          UUID.randomUUID()
        )

      async(service.fetchUser(user)(_.systemId)) {
        case (u, res) =>
          val student = getJson(res)

          u shouldBe user
          student.systemId shouldBe "inf001"
          student.campusId shouldBe "avram"
          student.email shouldBe "foo@foo.com"
          student.lastname shouldBe "Avram"
          student.firstname shouldBe "Robert"
          student.degreeAbbrev.value shouldBe "MI"
          student.registrationId.value shouldBe "12345678"
      }
    }

    "fetch an employee" in withKeycloak { service =>
      val user: User =
        Employee("lwmadmin", "fake", "fake", "fake", "fake", UUID.randomUUID())

      async(service.fetchUser(user)(_.systemId)) {
        case (u, res) =>
          val employee = getJson(res)

          u shouldBe user
          employee.systemId shouldBe "lwmadmin"
          employee.email shouldBe "uwe.muesse@th-koeln.de"
          employee.lastname shouldBe "Admin"
          employee.firstname shouldBe "LWM2"
          employee.degreeAbbrev shouldBe None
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
