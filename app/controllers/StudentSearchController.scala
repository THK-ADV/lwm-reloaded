package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext

import controllers.helper.RequestOps
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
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
    val studentSearchDao: StudentSearchDao,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with RequestOps {

  def dashboard(student: UUID) =
    contextFrom(GetAll).asyncAction { request =>
      import utils.Ops.OptionOps

      (for {
        user  <- request.currentUser.toFuture
        cards <- studentSearchDao.reportCards(user.id, student)
      } yield cards).rawResult
    }

  protected override def restrictedContext(restrictionId: UUID) =
    forbiddenAction()

  protected override def contextFrom = {
    case GetAll => PartialSecureBlock(List(StudentRole, EmployeeRole))
  }
}
