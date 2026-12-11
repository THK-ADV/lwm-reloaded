package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Try

import controllers.helper.TimeRangeTableFilter
import dao._
import dao.helper.TableFilter.labworkFilter
import database.ReportCardEntryDb
import database.ReportCardEntryTable
import models._
import play.api.libs.json.JsObject
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole._
import security.SecurityActionChain
import service._
import service.sheet.FileStreamResult
import service.sheet.ReportCardEntryExport
import service.ReportCardEntryService.ReportCardEntryDescription

object ReportCardEntryController {
  lazy val studentAttribute       = "student"
  lazy val courseAttribute        = "course"
  lazy val labworkAttribute       = "labwork"
  lazy val roomAttribute          = "room"
  lazy val scheduleEntryAttribute = "scheduleEntry"
  lazy val semesterAttribute      = "semester"

  implicit val writes2: Writes[(ReportCardEntryLike, Set[ReportCardRescheduledLike])] =
    (o: (ReportCardEntryLike, Set[ReportCardRescheduledLike])) => {
      val entry = Json.obj("entry" -> Json.toJson(o._1))
      if (o._2.isEmpty) entry else entry + ("reschedules" -> Json.toJson(o._2))
    }
}

@Singleton
final class ReportCardEntryController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val service: ReportCardEntryService,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractCRUDController[ReportCardEntryProtocol, ReportCardEntryTable, ReportCardEntryDb, ReportCardEntryLike](
      cc
    )
    with TimeRangeTableFilter[ReportCardEntryTable]
    with FileStreamResult {

  import controllers.ReportCardEntryController._
  import utils.date.DateTimeJsonFormatter._

  protected implicit override val writes: Writes[ReportCardEntryLike] = ReportCardEntryLike.writes

  protected implicit override val reads: Reads[ReportCardEntryProtocol] = ReportCardEntryProtocol.reads

  protected override def toDbModel(protocol: ReportCardEntryProtocol, existingId: Option[UUID]): ReportCardEntryDb = ???

  def getForStudent(student: String) =
    contextFrom(Get).asyncAction { request =>
      all(NonSecureBlock)(request.appending(studentAttribute -> Seq(student)))
    }

  def allFrom(course: String) =
    restrictedContext(course)(GetAll).asyncAction { request =>
      all(NonSecureBlock)(request.appending(courseAttribute -> Seq(course)))
    }

  def fromScheduleEntry(course: String, scheduleEntry: String) =
    restrictedContext(course)(GetAll).asyncAction { request =>
      val requestWithScheduleEntry = request.appending(scheduleEntryAttribute -> Seq(scheduleEntry))

      allWithFilter { (filter, defaults) =>
        service
          .withAnnotationCountAndReschedulesInLabwork(filter, defaults.atomic, defaults.lastModified)
          .jsonResult
      }(using requestWithScheduleEntry)
    }

  def withReschedules(course: String) =
    restrictedContext(course)(GetAll).asyncAction { request =>
      val newRequest = request.appending(courseAttribute -> Seq(course))

      allWithFilter { (filter, defaults) =>
        service
          .withReschedules(filter, defaults.atomic, defaults.valid, defaults.lastModified)
          .jsonResult
      }(using newRequest)
    }

  def invalidateFrom(course: String, labwork: String) =
    restrictedContext(course)(Delete).asyncAction { _ =>
      labwork.uuidF
        .flatMap(service.dao.invalidateByLabwork)
        .map(_.map(_.toUniqueEntity))
        .jsonResult
    }

  def createFrom(course: String, labwork: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      labwork.uuidF
        .flatMap(service.generate)
        .jsonResult
    }

  def countFrom(course: String, labwork: String) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      course.uuidF
        .zip(labwork.uuidF)
        .flatMap(t => service.dao.numberOfStudents(t._1, t._2))
        .jsonResult
    }

  def rescheduleCandidates(course: String, semester: String) =
    restrictedContext(course)(GetAll).asyncAction { request =>
      (for {
        cid        <- course.uuidF
        sid        <- semester.uuidF
        candidates <- service.rescheduleCandidates(cid, sid)
      } yield candidates.map {
        case (date, start, end, room, members) =>
          Json.obj(
            "date"    -> date,
            "start"   -> start,
            "end"     -> end,
            "room"    -> room,
            "members" -> members
          )
      }).jsonResult
    }

  def extend(course: String, labwork: String) =
    restrictedContext(course)(Create).asyncAction { implicit request =>
      implicit val reads: Reads[ReportCardEntryDescription] = Json.reads[ReportCardEntryDescription]

      (for {
        descriptions <- Future.fromTry(parseJsonArray(request)(using listReads(using reads)))
        labworkId    <- labwork.uuidF
        atomic = isAtomic(default = true)
        cards <- service.extendBy(labworkId, descriptions, atomic)
      } yield cards).jsonResult
    }

  def renderStatSheet(course: String, labwork: String) =
    restrictedContext(course)(Create).asyncAction { _ =>
      import utils.Ops.whenNonEmpty

      for {
        labworkId <- labwork.uuidF
        allCards  <- whenNonEmpty(abstractDao.get(List(labworkFilter(labworkId))))(() => "no report cards found")
        allCards0 = allCards.map(_.asInstanceOf[ReportCardEntryAtom]).toList
        labwork   = allCards0.head.labwork
        sheet     = ReportCardEntryExport.createSheet(allCards0, labwork)
      } yield toResult(sheet)
    }

  protected override def makeTableFilter(attribute: String, value: String): Try[TableFilterPredicate] = {
    import ReportCardEntryController._
    import ReportCardEntryDao._
    import dao.helper.TableFilter.semesterFilter

    (attribute, value) match {
      case (`studentAttribute`, s)       => s.makeUserFilter
      case (`courseAttribute`, c)        => c.makeCourseFilter
      case (`labworkAttribute`, l)       => l.makeLabworkFilter
      case (`roomAttribute`, r)          => r.makeRoomFilter
      case (`scheduleEntryAttribute`, s) => s.uuid.map(scheduleEntryFilter)
      case (`semesterAttribute`, s)      => s.uuid.map(semesterFilter)
      case _                             => makeTimeRangeFilter(attribute, value)
    }
  }

  protected override val abstractDao: AbstractDao[ReportCardEntryTable, ReportCardEntryDb, ReportCardEntryLike] =
    service.dao

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get => PartialSecureBlock(List(StudentRole))
    case _   => PartialSecureBlock(List(God))
  }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Create | Delete => SecureBlock(restrictionId, List(CourseManager))
    case Update          => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
    case GetAll          => SecureBlock(restrictionId, List(CourseManager, CourseEmployee, CourseAssistant))
    case _               => PartialSecureBlock(List(God))
  }
}
