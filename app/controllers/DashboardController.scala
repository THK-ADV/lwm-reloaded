package controllers

import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext

import controllers.helper._
import dao._
import play.api.mvc._
import security.LWMRole.EmployeeRole
import security.LWMRole.StudentRole
import security.SecurityActionChain

@Singleton
final class DashboardController @Inject() (
    cc: ControllerComponents,
    val dashboardDao: DashboardDao,
    val securedAction: SecurityActionChain
)(implicit executionContext: ExecutionContext)
    extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with RequestOps {

  def dashboard(ownEntriesOnly: Boolean) =
    contextFrom(Get).asyncAction { request =>
      import utils.Ops.OptionOps

      (for {
        user  <- request.currentUser.toFuture
        board <- dashboardDao.dashboard(user.id, ownEntriesOnly)
      } yield board).rawResult
    }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get => PartialSecureBlock(List(StudentRole, EmployeeRole))
  }
}
