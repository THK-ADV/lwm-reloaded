package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Try

import controllers.helper.TimeRangeTableFilter
import dao._
import database.ReportCardRescheduledDb
import database.ReportCardRescheduledTable
import models.ReportCardRescheduledLike
import models.ReportCardRescheduledProtocol
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.LWMRole.StudentRole
import security.SecurityActionChain
import utils.date.DateTimeOps._

object ReportCardRescheduledController {
  lazy val reportCardEntryAttribute = "reportCardEntry"
  lazy val studentAttribute         = "student"
  lazy val labworkAttribute         = "labwork"
  lazy val courseAttribute          = "course"
  lazy val roomAttribute            = "room"
}

@Singleton
final class ReportCardRescheduledController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: ReportCardRescheduledDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractCRUDController[
      ReportCardRescheduledProtocol,
      ReportCardRescheduledTable,
      ReportCardRescheduledDb,
      ReportCardRescheduledLike
    ](cc)
    with TimeRangeTableFilter[ReportCardRescheduledTable] {

  import controllers.ReportCardRescheduledController._

  protected implicit override val writes: Writes[ReportCardRescheduledLike] = ReportCardRescheduledLike.writes

  protected implicit override val reads: Reads[ReportCardRescheduledProtocol] = ReportCardRescheduledProtocol.reads

  protected override def makeTableFilter(attribute: String, value: String): Try[TableFilterPredicate] =
    (attribute, value) match {
      case (`reportCardEntryAttribute`, e) => e.makeReportCardEntryFilter
      case (`studentAttribute`, s)         => s.makeUserByReportCardEntryFilter
      case (`labworkAttribute`, l)         => l.makeLabworkByReportCardEntryFilter
      case (`courseAttribute`, c)          => c.makeCourseByReportCardEntryFilter
      case (`roomAttribute`, r)            => r.makeRoomByReportCardEntryFilter
      case _                               => makeTimeRangeFilter(attribute, value)
    }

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

  def forStudent(reportCardEntry: String) =
    contextFrom(GetAll).asyncAction { request =>
      import dao.helper.TableFilter.systemIdByReportCardEntryFilter
      import utils.Ops.OptionOps

      val newRequest = request.appending(reportCardEntryAttribute -> Seq(reportCardEntry))

      allWithFilter { (filter, defaults) =>
        (for {
          systemId <- Future.fromTry(request.systemId.toTry("No User ID found in request"))
          newFilter = systemIdByReportCardEntryFilter(systemId) :: filter
          reschedules <- abstractDao.get(newFilter, defaults.atomic, defaults.valid, defaults.lastModified)
        } yield reschedules).jsonResult
      }(using newRequest)
    }

  def createFrom(course: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      create(NonSecureBlock)(request)
    }

  def allFrom(course: String) =
    restrictedContext(course)(GetAll).asyncAction { request =>
      all(NonSecureBlock)(request.appending(courseAttribute -> Seq(course)))
    }

  def getFrom(course: String, id: String) =
    restrictedContext(course)(Get).asyncAction { request =>
      get(id, NonSecureBlock)(request)
    }

  def updateFrom(course: String, id: String) =
    restrictedContext(course)(Update).asyncAction { request =>
      update(id, NonSecureBlock)(request)
    }

  def invalidateFrom(course: String, id: String) =
    restrictedContext(course)(Delete).asyncAction { request =>
      invalidate(id, NonSecureBlock)(request)
    }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case _ => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case GetAll => PartialSecureBlock(List(StudentRole))
  }
}
