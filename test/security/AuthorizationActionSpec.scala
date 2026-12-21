package security

import scala.concurrent.Future

import auth.OAuthAuthorization
import auth.UserToken
import keycloakapi.KeycloakUser
import database.helper.UserStatus.EmployeeStatus
import base.LwmFakeApplication
import org.mockito.Mockito._
import org.scalatestplus.mockito.MockitoSugar
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import org.scalatestplus.play.PlaySpec
import play.api.inject.bind
import play.api.mvc._
import play.api.test._
import play.api.test.Helpers._

class AuthorizationActionSpec extends PlaySpec with GuiceOneAppPerSuite with LwmFakeApplication with MockitoSugar {

  val authMock = mock[OAuthAuthorization]

  val authAction = app.injector.instanceOf(classOf[AuthorizationAction])

  "A AuthorizationActionSpec" should {

    "pass user authorization" in {
      when(authMock.authorized(any)).thenReturn(
        Future.successful(
          UserToken("id", KeycloakUser("first", "last", "email", "campusId value", EmployeeStatus, Nil, None))
        )
      )

      val action = authAction((r: IdRequest[AnyContent]) => Results.Ok(r.campusId))
      val result = call(action, FakeRequest())

      status(result) mustEqual OK
      contentAsString(result) mustEqual "campusId value"
    }

    "return unauthorized when authorization fails" in {
      when(authMock.authorized(any))
        .thenReturn(Future.failed(new Throwable("some message")))

      val action = authAction((r: IdRequest[AnyContent]) => Results.Ok(r.campusId))
      val result = call(action, FakeRequest())

      status(result) mustEqual UNAUTHORIZED
      contentAsString(result).contains("some message") mustBe true
    }

    "keep stored data out of errors even when the action handles a failed database operation" in {
      val token = UserToken("id", KeycloakUser("first", "last", "email", "campusId", EmployeeStatus, Nil, None))
      when(authMock.authorized(any)).thenReturn(Future.successful(token))
      val errors = List(new java.sql.SQLException("private row"), dao.helper.ModelAlreadyExists("input", "private row"))
      errors.foreach { error =>
        val result = call(authAction.async(_ => Future.failed(error)), FakeRequest())
        status(result) mustEqual BAD_REQUEST
        (contentAsString(result) must not).include("private row")
      }
    }

    "not blame the login when the request of a known user fails" in {
      val token = UserToken("id", KeycloakUser("first", "last", "email", "campusId", EmployeeStatus, Nil, None))
      when(authMock.authorized(any)).thenReturn(Future.successful(token))

      val failures = List[IdRequest[AnyContent] => Future[Result]](
        _ => Future.failed(new Throwable("bad input")),
        _ => throw new IllegalArgumentException("bad input")
      )
      failures.foreach { block =>
        val result = call(authAction.async(block), FakeRequest())
        status(result) mustEqual BAD_REQUEST
        (contentAsJson(result) \ "message").as[String] mustEqual "bad input"
      }
    }
  }

  override def bindings =
    Seq(
      bind(classOf[OAuthAuthorization]).toInstance(authMock)
    )
}
