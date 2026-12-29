package security

import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.control.NonFatal
import scala.util.Failure
import scala.util.Success

import auth.OAuthAuthorization
import controllers.helper.RequestOps
import controllers.helper.ResultOps
import dao.AuthorityDao
import logger.AccessLoggingAction
import play.api.libs.json.Json
import play.api.mvc._
import play.api.mvc.Results.BadRequest
import play.api.mvc.Results.Forbidden
import play.api.mvc.Results.Unauthorized
import play.api.Logger

@Singleton
case class AuthorizationAction @Inject() (auth: OAuthAuthorization)(val parser: BodyParsers.Default)(
    implicit val executionContext: ExecutionContext
) extends ActionBuilder[IdRequest, AnyContent]
    with RequestOps {

  private val errorLogger = Logger("httpResponse")

  override def invokeBlock[A](request: Request[A], block: IdRequest[A] => Future[Result]): Future[Result] =
    auth
      .authorized(request)
      .map { token => IdRequest(request.withUserToken(token), token.profile.campusId) }
      .transformWith {
        case Success(authorized) =>
          Future
            .delegate(block(authorized))
            .recover {
              case denied: AuthorityDao.AccountDenied => Forbidden(message(denied))
              case NonFatal(e)                        =>
                errorLogger.error("request failed", e)
                BadRequest(message(e))
            }
            .map { result =>
              if (request.method != "GET") AccessLoggingAction.log(authorized, result)
              result
            }
        case Failure(e) => Future.successful(Unauthorized(message(e)))
      }

  private def message(error: Throwable) =
    Json.obj("status" -> "KO", "message" -> ResultOps.clientMessage(error))
}
