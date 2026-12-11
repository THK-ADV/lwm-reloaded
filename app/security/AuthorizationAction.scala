package security

import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.control.NonFatal

import auth.OAuthAuthorization
import auth.UserToken
import controllers.helper.RequestOps
import play.api.libs.json.Json
import play.api.mvc._
import play.api.mvc.Results.Unauthorized

@Singleton
case class AuthorizationAction @Inject() (auth: OAuthAuthorization)(val parser: BodyParsers.Default)(
    implicit val executionContext: ExecutionContext
) extends ActionBuilder[IdRequest, AnyContent]
    with RequestOps {

  override def invokeBlock[A](request: Request[A], block: IdRequest[A] => Future[Result]): Future[Result] =
    auth
      .authorized(request)
      .flatMap {
        case token: UserToken => block(IdRequest(request.withUserToken(token), token.systemId))
      }
      .recover {
        case NonFatal(e) =>
          Unauthorized(
            Json.obj(
              "status"  -> "KO",
              "message" -> e.getLocalizedMessage
            )
          )
      }
}
