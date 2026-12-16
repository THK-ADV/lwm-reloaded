package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Try

import controllers.helper.RequestOps
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import controllers.helper.Secured
import dao.AuthorityDao
import dao.StudentSearchDao
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import security.LWMRole.EmployeeRole
import security.LWMRole.StudentRole
import security.SecurityActionChain

@Singleton
final class StudentSearchController @Inject() (
    cc: ControllerComponents,
    val securedAction: SecurityActionChain,
    val authorityDao: AuthorityDao,
    val studentSearchDao: StudentSearchDao,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with Secured
    with SecureControllerContext
    with ResultOps
    with RequestOps {

  def dashboard(student: String) =
    contextFrom(GetAll).asyncAction { request =>
      import utils.Ops.OptionOps

      (for {
        systemId  <- Future.fromTry(request.systemId.toTry("No User ID found in request"))
        studentId <- Future.fromTry(Try(UUID.fromString(student)))
        cards     <- studentSearchDao.reportCards(systemId, studentId)
      } yield cards).rawResult
    }

  protected override def restrictedContext(restrictionId: String) =
    forbiddenAction()

  protected override def contextFrom = {
    case GetAll => PartialSecureBlock(List(StudentRole, EmployeeRole))
  }
}
