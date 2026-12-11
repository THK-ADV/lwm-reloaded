package security

import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.AuthorityDao
import play.api.libs.json.Json
import play.api.mvc.ActionRefiner
import play.api.mvc.Result
import play.api.mvc.Results.Conflict
import play.api.mvc.Results.InternalServerError

@Singleton
class AuthorityAction @Inject() (authorityDao: AuthorityDao)(implicit val executionContext: ExecutionContext)
    extends ActionRefiner[IdRequest, AuthRequest] {

  protected override def refine[A](request: IdRequest[A]): Future[Either[Result, AuthRequest[A]]] =
    authorityDao
      .authoritiesFor(request.systemId)
      .map { authorities =>
        if (authorities.nonEmpty)
          Right(AuthRequest(request, authorities))
        else
          Left(
            Conflict(
              Json.obj(
                "status"  -> "KO",
                "message" -> s"no user found with systemId ${request.systemId}"
              )
            )
          )
      }
      .recover {
        case t => Left(error(t.getLocalizedMessage))
      }

  private def error(message: String): Result =
    InternalServerError(
      Json.obj(
        "status"  -> "KO",
        "message" -> message
      )
    )
}
