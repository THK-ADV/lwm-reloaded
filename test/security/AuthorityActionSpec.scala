package security

import java.util.UUID

import scala.concurrent.Future

import base.LwmFakeApplication
import controllers.helper.RequestOps
import dao.AuthorityDao
import dao.UserDao
import org.mockito.Mockito._
import org.scalatestplus.mockito.MockitoSugar
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import org.scalatestplus.play.PlaySpec
import play.api.inject.bind
import play.api.inject.guice.GuiceableModule
import play.api.libs.json.Json
import play.api.mvc._
import play.api.test.FakeRequest
import play.api.test.Helpers._

class AuthorityActionSpec
    extends PlaySpec
    with GuiceOneAppPerSuite
    with LwmFakeApplication
    with MockitoSugar
    with RequestOps {

  val authDaoMock = mock[AuthorityDao]
  val userDaoMock = mock[UserDao]

  val authAction = app.injector.instanceOf(classOf[AuthorityAction])

  "A AuthorityActionSpec" should {

    "continue when authorities are found" in {
      val user = CurrentUser(UUID.randomUUID, Seq(Grant("role", Some(UUID.randomUUID))), isStaff = false)
      when(authDaoMock.currentUser(anyString)).thenReturn(Future.successful(Some(user)))

      val result = authAction.invokeBlock(
        IdRequest(FakeRequest(), "campusId value"),
        (r: AuthRequest[?]) => {
          r.user mustBe user
          r.currentUser mustBe Some(user)
          Future.successful(Results.Ok)
        }
      )

      status(result) mustBe OK
    }

    "fail with status code 'Conflict' if no authorities are found" in {
      val campusId = "inf123"
      when(authDaoMock.currentUser(campusId)).thenReturn(Future.successful(None))

      val result = authAction.invokeBlock(
        IdRequest(FakeRequest(), campusId),
        (r: AuthRequest[?]) => Future.successful(Results.Conflict)
      )

      status(result) mustBe CONFLICT
      contentAsJson(result) mustBe Json.obj("status" -> "KO", "message" -> s"no user found with campusId $campusId")
    }

    "forbid inactive accounts without triggering registration" in {
      when(authDaoMock.currentUser("inactive")).thenReturn(Future.failed(AuthorityDao.InvalidatedUser))
      val result = authAction.invokeBlock(
        IdRequest(FakeRequest(), "inactive"),
        (_: AuthRequest[?]) => Future.successful(Results.Ok)
      )
      status(result) mustBe FORBIDDEN
    }

    "omit database details when resolving authorities fails" in {
      when(authDaoMock.currentUser(anyString)).thenReturn(Future.failed(new java.sql.SQLException("private row")))
      val result = authAction.invokeBlock(
        IdRequest(FakeRequest(), "campusId value"),
        (r: AuthRequest[?]) => Future.successful(Results.Ok)
      )
      status(result) mustBe INTERNAL_SERVER_ERROR
      (contentAsString(result) must not).include("private row")
    }

    "fail when an exception is thrown" in {
      when(authDaoMock.currentUser(anyString)).thenReturn(Future.failed(new Throwable("some message")))

      val result = authAction.invokeBlock(
        IdRequest(FakeRequest(), "campusId value"),
        (r: AuthRequest[?]) => Future.successful(Results.Ok)
      )

      status(result) mustBe INTERNAL_SERVER_ERROR
      contentAsString(result).contains("some message") mustBe true
    }
  }

  protected override def bindings: Seq[GuiceableModule] =
    Seq(
      bind(classOf[AuthorityDao]).toInstance(authDaoMock),
      bind(classOf[UserDao]).toInstance(userDaoMock)
    )
}
