package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext

import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import dao.GroupDao
import dao.LabworkScope
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.SecurityActionChain
import service.sheet.FileStreamResult
import service.sheet.GroupMemberExport
import utils.Ops.ensure

@Singleton
final class GroupController @Inject() (
    cc: ControllerComponents,
    groupDao: GroupDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with FileStreamResult {

  def allFrom(course: UUID, labwork: UUID) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      groupDao.ofLabwork(course, labwork).rawResult
    }

  def renderGroupSheet(course: UUID, labwork: UUID) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      groupDao
        .transaction(for {
          header  <- LabworkScope.header(course, labwork)
          members <- groupDao.members(labwork)
          _       <- ensure(members.nonEmpty, "no groups found")
        } yield GroupMemberExport.createSheet(members, header.label))
        .jsonResult(toResult)
    }

  protected override def restrictedContext(restrictionId: UUID): PartialFunction[Rule, SecureContext] = {
    case GetAll => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()
}
