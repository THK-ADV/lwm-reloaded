package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext

import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import dao.RoleDao
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseManager
import security.SecurityActionChain

@Singleton
final class RoleController @Inject() (
    cc: ControllerComponents,
    roleDao: RoleDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps {

  /** The roles which can be granted within a course. */
  def allFrom(course: UUID) =
    restrictedContext(course)(GetAll).asyncAction(_ => roleDao.get(List(RoleDao.courseRelated)).jsonResult)

  protected override def restrictedContext(restrictionId: UUID): PartialFunction[Rule, SecureContext] = {
    case GetAll => SecureBlock(restrictionId, List(CourseManager))
  }
}
