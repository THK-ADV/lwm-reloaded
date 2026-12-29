package controllers.helper

import java.util.UUID

import scala.concurrent.Future

import play.api.mvc._
import security.LWMRole
import security.LWMRole.BasicRole
import security.LWMRole.CourseRelatedRole
import security.SecurityActionChain

trait SecureControllerContext {
  self: BaseController =>

  protected final def forbiddenAction(): PartialFunction[Rule, SecureContext] = {
    case _ => PartialSecureBlock(List(LWMRole.God))
  }

  protected def restrictedContext(restrictionId: UUID): PartialFunction[Rule, SecureContext] = forbiddenAction()

  protected def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()

  protected def securedAction: SecurityActionChain

  sealed trait SecureContext {

    infix def asyncAction(block: Request[AnyContent] => Future[Result]): Action[AnyContent] =
      this match {
        case SecureBlock(id, roles)    => securedAction.securedAsync(Some(id), roles)(block)
        case PartialSecureBlock(roles) => securedAction.securedAsync(None, roles)(block)
        case NonSecureBlock            => Action.async(block)
      }
  }

  case class SecureBlock(restrictionRef: UUID, roles: List[CourseRelatedRole]) extends SecureContext

  case class PartialSecureBlock(roles: List[BasicRole]) extends SecureContext

  case object NonSecureBlock extends SecureContext

  sealed trait Rule

  case object Create extends Rule

  case object Delete extends Rule

  case object GetAll extends Rule

  case object Get extends Rule

  case object Update extends Rule
}
