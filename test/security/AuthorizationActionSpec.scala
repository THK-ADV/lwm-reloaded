package security

import java.sql.SQLException

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

import auth.OAuthAuthorization
import auth.UserToken
import dao.helper.ModelAlreadyExists
import database.helper.UserStatus.EmployeeStatus
import keycloakapi.KeycloakUser
import org.mockito.ArgumentMatchers.any
import org.mockito.Mockito.when
import org.scalatestplus.mockito.MockitoSugar
import org.scalatestplus.play.PlaySpec
import play.api.mvc._
import play.api.test.FakeRequest
import play.api.test.Helpers._

class AuthorizationActionSpec extends PlaySpec with MockitoSugar {

  private def send(login: Future[UserToken])(block: => Future[Result]) = {
    val auth = mock[OAuthAuthorization]
    when(auth.authorized(any())).thenReturn(login)
    AuthorizationAction(auth)(new BodyParsers.Default(stubControllerComponents().parsers))
      .invokeBlock(FakeRequest(), (_: IdRequest[AnyContent]) => block)
  }

  private def message(result: Future[Result]) = (contentAsJson(result) \ "message").as[String]

  "An AuthorizationAction" should {
    "answer 401 with the reason when the login fails" in {
      val result = send(Future.failed(new Throwable("some message")))(Future.successful(Results.Ok))
      status(result) mustBe UNAUTHORIZED
      message(result) mustBe "some message"
    }

    "answer 400 without stored data when the request of a known user fails" in {
      val login = Future.successful(
        UserToken("id", KeycloakUser("first", "last", "email", "campusId", EmployeeStatus, Nil, None))
      )
      for (block <- List(() => Future.failed(new Throwable("bad input")), () => throw new Throwable("bad input"))) {
        val result = send(login)(block())
        status(result) mustBe BAD_REQUEST
        message(result) mustBe "bad input"
      }
      for (error <- List(new SQLException("private row"), ModelAlreadyExists("input", "private row"))) {
        val result = send(login)(Future.failed(error))
        status(result) mustBe BAD_REQUEST
        (message(result) must not).include("private row")
      }
    }
  }
}
