package security

import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper.RequestOps
import controllers.helper.ResultOps
import dao.AuthorityDao
import play.api.libs.json.Json
import play.api.mvc.ActionRefiner
import play.api.mvc.Result
import play.api.mvc.Results.Conflict
import play.api.mvc.Results.Forbidden
import play.api.mvc.Results.InternalServerError

@Singleton
class AuthorityAction @Inject() (authorityDao: AuthorityDao)(implicit val executionContext: ExecutionContext)
    extends ActionRefiner[IdRequest, AuthRequest]
    with RequestOps {

  protected override def refine[A](request: IdRequest[A]): Future[Either[Result, AuthRequest[A]]] =
    authorityDao
      .currentUser(request.campusId)
      .map {
        case Some(user) if request.userToken.exists(t => user.isStaff != t.profile.status.isStaff) =>
          Left(Conflict(Json.obj("message" -> "CampusID profile changed")))
        case Some(user) => Right(AuthRequest(request.withCurrentUser(user), user))
        case None       =>
          Left(Conflict(Json.obj("message" -> s"no user found with campusId ${request.campusId}")))
      }
      .recover {
        case denied: AuthorityDao.AccountDenied =>
          Left(Forbidden(Json.obj("message" -> denied.getMessage)))
        case t => Left(InternalServerError(Json.obj("message" -> ResultOps.clientMessage(t))))
      }
}
