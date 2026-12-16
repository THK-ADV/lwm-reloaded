package security

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import play.api.libs.json.Json
import play.api.mvc._
import play.api.mvc.Results.Forbidden

trait SecurityActionChain {
  def authorizationAction: AuthorizationAction

  protected def authorityAction: AuthorityAction

  def secured[R <: LWMRole](restricted: Option[UUID], required: List[R])(
      block: Request[AnyContent] => Result
  ): Action[AnyContent]

  def securedAsync[R <: LWMRole](restricted: Option[UUID], required: List[R])(
      block: Request[AnyContent] => Future[Result]
  ): Action[AnyContent]
}

final class SecurityActionChainImpl @Inject() (
    val authorizationAction: AuthorizationAction,
    val authorityAction: AuthorityAction,
    ctx: ExecutionContext
) extends SecurityActionChain {

  def secured[R <: LWMRole](restricted: Option[UUID], required: List[R])(
      block: Request[AnyContent] => Result
  ): Action[AnyContent] =
    allowed(restricted, required).apply(block)

  def securedAsync[R <: LWMRole](restricted: Option[UUID], required: List[R])(
      block: Request[AnyContent] => Future[Result]
  ): Action[AnyContent] =
    allowed(restricted, required).async(block)

  private def allowed(course: Option[UUID], required: List[LWMRole]) =
    authorizationAction
      .andThen(authorityAction)
      .andThen(new ActionFilter[AuthRequest] {
        protected override def filter[A](request: AuthRequest[A]): Future[Option[Result]] =
          Future.successful(Option.when(!request.user.isAuthorized(course, required))(insufficientPermissions))

        protected override def executionContext: ExecutionContext = ctx
      })

  private val insufficientPermissions =
    Forbidden(
      Json.obj(
        "status"  -> "KO",
        "message" -> "Insufficient permissions for given action"
      )
    )
}
