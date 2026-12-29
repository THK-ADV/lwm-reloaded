package security

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import play.api.libs.json.Json
import play.api.mvc._
import play.api.mvc.Results.Forbidden

final class SecurityActionChain @Inject() (
    val authorizationAction: AuthorizationAction,
    authorityAction: AuthorityAction,
    ctx: ExecutionContext
) {

  def securedAsync(course: Option[UUID], required: List[LWMRole])(
      block: Request[AnyContent] => Future[Result]
  ): Action[AnyContent] =
    authorizationAction
      .andThen(authorityAction)
      .andThen(new ActionFilter[AuthRequest] {
        protected override def filter[A](request: AuthRequest[A]): Future[Option[Result]] =
          Future.successful(Option.when(!request.user.isAuthorized(course, required))(insufficientPermissions))

        protected override def executionContext: ExecutionContext = ctx
      })
      .async(block)

  private val insufficientPermissions =
    Forbidden(
      Json.obj(
        "status"  -> "KO",
        "message" -> "Insufficient permissions for given action"
      )
    )
}
