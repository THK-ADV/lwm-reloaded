package security

import java.sql.SQLException

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

import dao.AuthorityDao
import org.mockito.Mockito.when
import org.scalatestplus.mockito.MockitoSugar
import org.scalatestplus.play.PlaySpec
import play.api.mvc.Results
import play.api.test.FakeRequest
import play.api.test.Helpers._

class AuthorityActionSpec extends PlaySpec with MockitoSugar {

  "An AuthorityAction" should {
    "answer 500 with the cause, but without database details, when resolving authorities fails" in {
      val authorityDao             = mock[AuthorityDao]
      val action                   = new AuthorityAction(authorityDao)
      def answer(error: Throwable) = {
        when(authorityDao.currentUser("id")).thenReturn(Future.failed(error))
        val result =
          action.invokeBlock(IdRequest(FakeRequest(), "id"), (_: AuthRequest[?]) => Future.successful(Results.Ok))
        status(result) mustBe INTERNAL_SERVER_ERROR
        contentAsString(result)
      }

      answer(new Throwable("some message")) must include("some message")
      (answer(new SQLException("private row")) must not).include("private row")
    }
  }
}
