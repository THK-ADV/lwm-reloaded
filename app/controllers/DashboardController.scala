package controllers

import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper._
import dao._
import play.api.mvc._
import security.LWMRole.EmployeeRole
import security.LWMRole.God
import security.LWMRole.StudentRole
import security.SecurityActionChain

object DashboardController {
  lazy val ownEntriesOnlyAttribute = "ownEntriesOnly"
}

@Singleton
final class DashboardController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val dashboardDao: DashboardDao,
    val securedAction: SecurityActionChain
)(implicit executionContext: ExecutionContext)
    extends AbstractController(cc)
    with Secured
    with SecureControllerContext
    with ResultOps
    with AttributeFilter
    with RequestOps {

  import DashboardController._

  def dashboard =
    contextFrom(Get).asyncAction { request =>
      import utils.Ops.OptionOps

      (for {
        systemId <- Future.fromTry(request.systemId.toTry("No User ID found in request"))
        ownEntriesOnly = boolOf(request.queryString)(ownEntriesOnlyAttribute).getOrElse(true)
        board <- dashboardDao.dashboard(systemId, ownEntriesOnly)
      } yield board).rawResult
    }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get => PartialSecureBlock(List(StudentRole, EmployeeRole))
    case _   => PartialSecureBlock(List(God))
  }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] =
    forbiddenAction()
}
