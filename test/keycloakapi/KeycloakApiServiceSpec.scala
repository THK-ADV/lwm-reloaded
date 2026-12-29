package keycloakapi

import auth.KeycloakRealm
import database.helper.UserStatus._
import base.LwmFakeApplication
import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.libs.json.JsObject
import play.api.libs.json.Json
import play.api.libs.ws.WSClient
import play.api.mvc.Results._
import play.api.routing.sird._
import play.core.server.Server

class KeycloakApiServiceSpec
    extends AnyWordSpec
    with TestBaseDefinition
    with GuiceOneAppPerSuite
    with LwmFakeApplication {

  private val bearerToken = Json.obj("access_token" -> "access", "token_type" -> "bearer")

  private def account(username: String, firstname: String, lastname: String, attributes: JsObject) =
    Json.obj(
      "username"   -> username,
      "firstName"  -> firstname,
      "lastName"   -> lastname,
      "email"      -> s"$username@example.org",
      "enabled"    -> true,
      "attributes" -> attributes
    )

  private val student = account(
    "avram",
    "Robert",
    "Avram",
    Json.obj(
      "campus-affiliation-type" -> List("student", "member"),
      "student-id"              -> List("12345678"),
      "campus-study-program"    -> List("MIB")
    )
  )

  private val employee =
    account("lwmadmin", "LWM2", "Admin", Json.obj("campus-affiliation-type" -> List("employee", "member")))

  private val service = app.injector.instanceOf(classOf[KeycloakApiService])

  private def withKeycloak(test: KeycloakApiService => Unit): Unit =
    withTokenCounter((service, _) => test(service))

  private def withTokenCounter(test: (KeycloakApiService, java.util.concurrent.atomic.AtomicInteger) => Unit): Unit =
    withTokenLifetime(60)(test)

  private def withTokenLifetime(
      seconds: Int
  )(test: (KeycloakApiService, java.util.concurrent.atomic.AtomicInteger) => Unit): Unit = {
    val requests = new java.util.concurrent.atomic.AtomicInteger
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
              Ok(bearerToken ++ Json.obj("expires_in" -> seconds))
            } else Unauthorized
          }
        case GET(p"/auth/admin/realms/test/users" ? q"username=$name") =>
          defaultActionBuilder { request =>
            if (
              !request.headers.get("Authorization").contains("bearer access") || !request
                .getQueryString("exact")
                .contains("true")
            ) Unauthorized
            else
              name match {
                case "reject"                       => Unauthorized
                case "renew" if requests.get() == 1 => Unauthorized
                case "avram" | "renew"              => Ok(Json.arr(student))
                case "lwmadmin"                     => Ok(Json.arr(employee))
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

    "reject disabled accounts and LDAP records with a matching username" in {
      for (patch <- List(Json.obj("enabled" -> false), Json.obj("federationLink" -> "ldap"))) {
        (student ++ patch).validate[KeycloakUser].isError shouldBe true
      }
    }

    "authenticate to lwm-backend" in withKeycloak { service =>
      async(service.authenticate)(assertBearerToken)
    }

    "share one in-flight authentication and renew once on 401" in withTokenCounter { (service, requests) =>
      import scala.concurrent.ExecutionContext.Implicits.global
      async(scala.concurrent.Future.sequence(List.fill(8)(service.fetchUser("avram")))) { profiles =>
        profiles.map(_.campusId).toSet shouldBe Set("avram")
        requests.get() shouldBe 1
      }
      async(service.fetchUser("renew"))(_.campusId shouldBe "avram")
      requests.get() shouldBe 2
      async(service.fetchUser("reject").failed)(_.getMessage should include("401"))
      requests.get() shouldBe 3
    }

    "avoid reusing a token near expiry" in withTokenLifetime(1) { (service, requests) =>
      async(service.fetchUser("avram"))(_.campusId shouldBe "avram")
      async(service.fetchUser("avram"))(_.campusId shouldBe "avram")
      requests.get() shouldBe 2
    }

    "fetch a student" in withKeycloak { service =>
      async(service.fetchUser("avram")) { student =>
        student.status shouldBe StudentStatus
        student.campusId shouldBe "avram"
        student.email shouldBe "avram@example.org"
        student.lastname shouldBe "Avram"
        student.firstname shouldBe "Robert"
        student.studyPrograms shouldBe List("MIB")
        student.registrationId.value shouldBe "12345678"
      }
    }

    "tell why a profile can't be used" in withKeycloak { service =>
      async(service.fetchUser("nobody").failed)(_.getMessage shouldBe "expect exactly one user, but found 0")
    }

    "fetch an employee" in withKeycloak { service =>
      async(service.fetchUser("lwmadmin")) { employee =>
        employee.status shouldBe EmployeeStatus
        employee.email shouldBe "lwmadmin@example.org"
        employee.lastname shouldBe "Admin"
        employee.firstname shouldBe "LWM2"
        employee.studyPrograms shouldBe empty
        employee.registrationId shouldBe None
      }
    }
  }

  def assertBearerToken(bearerToken: String) = {
    val Array(bearer, token) = bearerToken.split(" ")
    bearer shouldBe "bearer"
    token.nonEmpty shouldBe true
  }
}
