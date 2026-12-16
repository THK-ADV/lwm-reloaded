package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.AuthorityDao
import dao.ReportCardEntryTypeDao
import database.ReportCardEntryTypeDb
import database.ReportCardEntryTypeTable
import models.ReportCardEntryType
import models.ReportCardEntryTypeProtocol
import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseAssistant
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.LWMRole.God
import security.SecurityActionChain

@Singleton
class ReportCardEntryTypeController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: ReportCardEntryTypeDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractQueryController[
      ReportCardEntryTypeTable,
      ReportCardEntryTypeDb,
      ReportCardEntryType
    ](cc) {

  import logger.AccessLoggingAction.log

  case class BatchUpdateRequest(
      users: List[UUID],
      assignmentEntry: UUID,
      entryType: String,
      bool: Option[Boolean],
      int: Option[Int]
  )

  private val batchReads: Reads[BatchUpdateRequest] = Json.reads[BatchUpdateRequest]

  protected implicit override val writes: Writes[ReportCardEntryType] = ReportCardEntryType.writes

  def updateFrom(course: String, id: String) =
    restrictedContext(course)(Update).asyncAction(log { request =>
      for {
        courseId <- course.uuidF
        uuid     <- id.uuidF
        protocol <- Future.fromTry(parseJson[ReportCardEntryTypeProtocol](request))
        result   <- ifFound(abstractDao.updateFields(courseId, uuid, protocol.bool, protocol.int), uuid) {
          Future.successful(ReportCardEntryType(protocol.entryType, protocol.bool, protocol.int, uuid)).jsonResult
        }
      } yield result
    })

  def batchUpdate(course: String, labwork: String) =
    restrictedContext(course)(Update).asyncAction { request =>
      for {
        cid <- course.uuidF
        lid <- labwork.uuidF
        p   <- Future.fromTry(parseJson(request)(using batchReads))
        _   <-
          if (p.bool.isDefined || p.int.isDefined) Future.unit
          else Future.failed(new Throwable("either bool or int must be set"))
        res <- abstractDao.updateMany(cid, lid, p.users, p.assignmentEntry, p.entryType, p.bool, p.int)
      } yield Created(Json.toJson(res))
    }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Update => SecureBlock(restrictionId, List(CourseManager, CourseEmployee, CourseAssistant))
    case _      => PartialSecureBlock(List(God))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] =
    forbiddenAction()
}
