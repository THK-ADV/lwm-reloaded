package security

import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.control.NonFatal
import scala.util.Failure
import scala.util.Success

import auth.OAuthAuthorization
import auth.UserToken
import controllers.helper.RequestOps
import controllers.helper.ResultOps
import play.api.libs.json.Json
import play.api.mvc._
import play.api.mvc.Results.BadRequest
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
      .map { case token: UserToken => IdRequest(request.withUserToken(token), token.systemId) }
      .transformWith {
        case Success(authorized) =>
          Future.delegate(block(authorized)).recover {
            case NonFatal(e) =>
              errorLogger.error("request failed", e)
              BadRequest(message(e))
          }
        case Failure(e) => Future.successful(Unauthorized(message(e)))
      }

  private def message(error: Throwable) =
    Json.obj("status" -> "KO", "message" -> ResultOps.clientMessage(error))
}
