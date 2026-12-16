package controllers

import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao._
import database.ReportCardEntryDb
import database.ReportCardEntryTable
import models._
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole._
import security.SecurityActionChain
import service.sheet.FileStreamResult
import service.sheet.ReportCardEntryExport
import utils.Ops.whenNonEmpty
import utils.Ops.OptionOps

@Singleton
final class ReportCardEntryController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: ReportCardEntryDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractQueryController[ReportCardEntryTable, ReportCardEntryDb, ReportCardEntryLike](cc)
    with FileStreamResult {

  protected implicit override val writes: Writes[ReportCardEntryLike] = ReportCardEntryLike.writes

  /** Students only see their own report card, which is why the student is taken from the token. */
  def ownFrom(labwork: String) =
    contextFrom(Get).asyncAction { request =>
      (for {
        labworkId <- labwork.uuidF
        systemId  <- Future.fromTry(request.systemId.toTry("No User ID found in request"))
        cards     <- abstractDao.ofStudent(systemId, labworkId)
      } yield cards).rawResult
    }

  def studentsFrom(course: String, labwork: String) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      (for {
        courseId  <- course.uuidF
        labworkId <- labwork.uuidF
        students  <- abstractDao.studentsOf(courseId, labworkId)
      } yield students).rawResult
    }

  def statisticsFrom(course: String, semester: String) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      (for {
        courseId   <- course.uuidF
        semesterId <- semester.uuidF
        statistics <- abstractDao.statistics(courseId, semesterId)
      } yield statistics).rawResult(semester)
    }

  def fromScheduleEntry(course: String, scheduleEntry: String) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      (for {
        courseId        <- course.uuidF
        scheduleEntryId <- scheduleEntry.uuidF
        participants    <- abstractDao.participantsOf(courseId, scheduleEntryId)
      } yield participants).rawResult
    }

  def rescheduleCandidates(course: String, semester: String) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      (for {
        courseId   <- course.uuidF
        semesterId <- semester.uuidF
        candidates <- abstractDao.rescheduleCandidates(courseId, semesterId)
      } yield candidates).rawResult
    }

  def countFrom(course: String, labwork: String) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      (for {
        courseId  <- course.uuidF
        labworkId <- labwork.uuidF
        students  <- abstractDao.numberOfStudents(courseId, labworkId)
      } yield students).jsonResult
    }

  def createFrom(course: String, labwork: String) =
    restrictedContext(course)(Create).asyncAction { _ =>
      (for {
        courseId  <- course.uuidF
        labworkId <- labwork.uuidF
        students  <- abstractDao.createFromSchedule(courseId, labworkId)
      } yield students).jsonResult
    }

  def extend(course: String, labwork: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      (for {
        entries   <- Future.fromTry(parseJson[List[ReportCardEntryDescription]](request))
        courseId  <- course.uuidF
        labworkId <- labwork.uuidF
        cards     <- abstractDao.extend(courseId, labworkId, entries)
      } yield cards).jsonResult
    }

  def invalidateFrom(course: String, labwork: String) =
    restrictedContext(course)(Delete).asyncAction { _ =>
      (for {
        courseId  <- course.uuidF
        labworkId <- labwork.uuidF
        cards     <- abstractDao.invalidateOf(courseId, labworkId)
      } yield cards).jsonResult
    }

  def renderStatSheet(course: String, labwork: String) =
    restrictedContext(course)(Create).asyncAction { _ =>
      for {
        courseId  <- course.uuidF
        labworkId <- labwork.uuidF
        rows      <- whenNonEmpty(abstractDao.summaries(courseId, labworkId))(() => "no report cards found")
      } yield toResult(ReportCardEntryExport.createSheet(rows.map(_._2), rows.head._1))
    }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get => PartialSecureBlock(List(StudentRole))
    case _   => PartialSecureBlock(List(God))
  }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Create | Delete => SecureBlock(restrictionId, List(CourseManager))
    case GetAll          => SecureBlock(restrictionId, List(CourseManager, CourseEmployee, CourseAssistant))
    case _               => PartialSecureBlock(List(God))
  }
}
