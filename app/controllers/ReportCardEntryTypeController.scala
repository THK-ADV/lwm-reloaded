package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper.JsonParser
import controllers.helper.RequestOps
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import controllers.helper.Secured
import dao.AuthorityDao
import dao.ReportCardEntryTypeDao
import models.ReportCardEntryType
import models.ReportCardEntryTypeProtocol
import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseAssistant
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.SecurityActionChain
import utils.Ops.OptionOps

@Singleton
class ReportCardEntryTypeController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    entryTypeDao: ReportCardEntryTypeDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with RequestOps
    with Secured
    with SecureControllerContext
    with ResultOps
    with JsonParser {

  import logger.AccessLoggingAction.log

  case class BatchUpdateRequest(
      users: List[UUID],
      assignmentEntry: UUID,
      entryType: String,
      bool: Option[Boolean],
      int: Option[Int]
  )

  private val batchReads: Reads[BatchUpdateRequest] = Json.reads[BatchUpdateRequest]

  def updateFrom(course: UUID, id: UUID) =
    restrictedContext(course.toString)(Update).asyncAction(log { request =>
      for {
        protocol <- Future.fromTry(parseJson[ReportCardEntryTypeProtocol](request))
        grader   <- request.currentUser.toFuture
        updated  <- entryTypeDao.updateFields(course, id, grader.id, protocol.bool, protocol.int)
      } yield
        if (updated > 0) ok(ReportCardEntryType(protocol.entryType, protocol.bool, protocol.int, id))
        else notFound(id.toString)
    })

  def batchUpdate(course: UUID, labwork: UUID) =
    restrictedContext(course.toString)(Update).asyncAction { request =>
      for {
        p <- Future.fromTry(parseJson(request)(using batchReads))
        _ <-
          if (p.bool.isDefined || p.int.isDefined) Future.unit
          else Future.failed(new Throwable("either bool or int must be set"))
        grader <- request.currentUser.toFuture
        result <-
          if (p.users.contains(grader.id)) Future.successful(Forbidden)
          else
            entryTypeDao
              .updateMany(course, labwork, p.users, p.assignmentEntry, p.entryType, p.bool, p.int)
              .map(n => Created(Json.toJson(n)))
      } yield result
    }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Update => SecureBlock(restrictionId, List(CourseManager, CourseEmployee, CourseAssistant))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] =
    forbiddenAction()
}
