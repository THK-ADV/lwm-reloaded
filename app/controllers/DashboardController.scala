package controllers

import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper._
import dao._
import database.helper.LdapUserStatus
import security.LWMRole.EmployeeRole
import security.LWMRole.God
import security.LWMRole.StudentRole
import models.CourseAtom
import models.Dashboard
import models.EmployeeDashboard
import models.StudentDashboard
import play.api.libs.json.JsString
import play.api.libs.json.Json
import play.api.libs.json.Writes
import play.api.mvc._
import security.SecurityActionChain
import service.dashboard.DashboardConfig
import service.dashboard.DashboardService

object DashboardController {
  lazy val numberOfUpcomingElementsAttribute = "numberOfUpcomingElements"
  lazy val entriesSinceNowAttribute          = "entriesSinceNow"
  lazy val sortedByDateAttribute             = "sortedByDate"
  lazy val ownEntriesOnlyAttribute           = "ownEntriesOnly"
}

@Singleton
final class DashboardController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val service: DashboardService,
    val securedAction: SecurityActionChain
)(implicit executionContext: ExecutionContext)
    extends AbstractController(cc)
    with Secured
    with SecureControllerContext
    with ResultOps
    with AttributeFilter
    with RequestOps {

  implicit val dashboardWrites: Writes[Dashboard] = {
    implicit def ldapStatusWrites: Writes[LdapUserStatus] =
      (o: LdapUserStatus) => JsString(o.label)

    {
      case s: StudentDashboard =>
        Json.writes[StudentDashboard].writes(s)
      case e: EmployeeDashboard =>
        implicit def courseWrites: Writes[CourseAtom] = models.CourseAtom.writes

        Json.writes[EmployeeDashboard].writes(e)
    }
  }

  def dashboard =
    contextFrom(Get).asyncAction { request =>
      import utils.Ops.OptionOps

      (for {
        id <- Future.fromTry(request.systemId.toTry("No User ID found in request"))
        config = parseConfig(request)
        board <- service.dashboard(id, config)
      } yield board).jsonResult
    }

  private def parseConfig(request: Request[AnyContent]): DashboardConfig = {
    import controllers.DashboardController._

    DashboardConfig(
      isAtomic(default = true)(using request),
      intOf(request.queryString)(numberOfUpcomingElementsAttribute),
      boolOf(request.queryString)(entriesSinceNowAttribute).getOrElse(true),
      boolOf(request.queryString)(sortedByDateAttribute).getOrElse(true),
      boolOf(request.queryString)(ownEntriesOnlyAttribute).getOrElse(true),
    )
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get => PartialSecureBlock(List(StudentRole, EmployeeRole))
    case _   => PartialSecureBlock(List(God))
  }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] =
    forbiddenAction()
}
