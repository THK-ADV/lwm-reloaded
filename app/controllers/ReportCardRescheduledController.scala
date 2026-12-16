package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao._
import dao.helper.TableFilter.courseFilter
import dao.helper.TableFilter.idFilter
import database.ReportCardRescheduledDb
import database.ReportCardRescheduledTable
import models.ReportCardRescheduledLike
import models.ReportCardRescheduledProtocol
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.SecurityActionChain
import utils.date.DateTimeOps._

@Singleton
final class ReportCardRescheduledController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: ReportCardRescheduledDao,
    reportCardEntryDao: ReportCardEntryDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractCRUDController[
      ReportCardRescheduledProtocol,
      ReportCardRescheduledTable,
      ReportCardRescheduledDb,
      ReportCardRescheduledLike
    ](cc) {

  protected implicit override val writes: Writes[ReportCardRescheduledLike] = ReportCardRescheduledLike.writes

  protected implicit override val reads: Reads[ReportCardRescheduledProtocol] = ReportCardRescheduledProtocol.reads

  protected override def toDbModel(
      protocol: ReportCardRescheduledProtocol,
      existingId: Option[UUID]
  ): ReportCardRescheduledDb =
    ReportCardRescheduledDb(
      protocol.reportCardEntry,
      protocol.date.sqlDate,
      protocol.start.sqlTime,
      protocol.end.sqlTime,
      protocol.room,
      protocol.reason,
      id = existingId.getOrElse(UUID.randomUUID)
    )

  def createFrom(course: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      for {
        courseId <- course.uuidF
        entry    <- Future.fromTry(parseJson(request)).map(_.reportCardEntry)
        entries = reportCardEntryDao.count(List(idFilter(entry), courseFilter(courseId)))
        result <- ifFound(entries, entry)(create(NonSecureBlock)(request))
      } yield result
    }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case _ => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()
}
