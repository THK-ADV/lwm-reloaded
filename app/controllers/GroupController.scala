package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext

import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import controllers.helper.Secured
import dao.AuthorityDao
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
    val authorityDao: AuthorityDao,
    groupDao: GroupDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with Secured
    with SecureControllerContext
    with ResultOps
    with FileStreamResult {

  def allFrom(course: String, labwork: UUID) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      groupDao.ofLabwork(UUID.fromString(course), labwork).rawResult
    }

  def renderGroupSheet(course: String, labwork: UUID) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      groupDao
        .transaction(for {
          header  <- LabworkScope.header(UUID.fromString(course), labwork)
          members <- groupDao.members(labwork)
          _       <- ensure(members.nonEmpty, "no groups found")
        } yield GroupMemberExport.createSheet(members, header.label))
        .jsonResult(toResult)
    }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case GetAll => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()
}
