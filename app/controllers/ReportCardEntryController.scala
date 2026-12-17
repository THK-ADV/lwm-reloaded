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
import dao.ReportCardEntryDao
import models.ReportCardEntryDescription
import play.api.mvc.AbstractController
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
    reportCardEntryDao: ReportCardEntryDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with Secured
    with SecureControllerContext
    with ResultOps
    with RequestOps
    with JsonParser
    with FileStreamResult {

  /** Students only see their own report card, which is why the student is taken from the token. */
  def ownFrom(labwork: UUID) =
    contextFrom(Get).asyncAction { request =>
      request.currentUser.toFuture.flatMap(user => reportCardEntryDao.ofStudent(user.id, labwork)).rawResult
    }

  def studentsFrom(course: UUID, labwork: UUID) =
    restrictedContext(course.toString)(GetAll).asyncAction { _ =>
      reportCardEntryDao.studentsOf(course, labwork).rawResult
    }

  def statisticsFrom(course: UUID, semester: UUID) =
    restrictedContext(course.toString)(GetAll).asyncAction { _ =>
      reportCardEntryDao.statistics(course, semester).rawResult(semester.toString)
    }

  def fromScheduleEntry(course: UUID, scheduleEntry: UUID) =
    restrictedContext(course.toString)(GetAll).asyncAction { _ =>
      reportCardEntryDao.participantsOf(course, scheduleEntry).rawResult
    }

  def rescheduleCandidates(course: UUID, semester: UUID) =
    restrictedContext(course.toString)(GetAll).asyncAction { _ =>
      reportCardEntryDao.rescheduleCandidates(course, semester).rawResult
    }

  def countFrom(course: UUID, labwork: UUID) =
    restrictedContext(course.toString)(GetAll).asyncAction { _ =>
      reportCardEntryDao.numberOfStudents(course, labwork).jsonResult
    }

  def createFrom(course: UUID, labwork: UUID) =
    restrictedContext(course.toString)(Create).asyncAction { _ =>
      reportCardEntryDao.createFromSchedule(course, labwork).jsonResult
    }

  def extend(course: UUID, labwork: UUID) =
    restrictedContext(course.toString)(Create).asyncAction { request =>
      Future
        .fromTry(parseJson[List[ReportCardEntryDescription]](request))
        .flatMap(reportCardEntryDao.extend(course, labwork, _))
        .jsonResult
    }

  def invalidateFrom(course: UUID, labwork: UUID) =
    restrictedContext(course.toString)(Delete).asyncAction { _ =>
      reportCardEntryDao.invalidateOf(course, labwork).jsonResult
    }

  def renderStatSheet(course: UUID, labwork: UUID) =
    restrictedContext(course.toString)(Create).asyncAction { _ =>
      whenNonEmpty(reportCardEntryDao.summaries(course, labwork))(() => "no report cards found")
        .map(rows => toResult(ReportCardEntryExport.createSheet(rows.map(_._2), rows.head._1)))
    }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get => PartialSecureBlock(List(StudentRole))
  }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Create | Delete => SecureBlock(restrictionId, List(CourseManager))
    case GetAll          => SecureBlock(restrictionId, List(CourseManager, CourseEmployee, CourseAssistant))
  }
}
