package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper.AttributeFilter
import controllers.helper.GroupingStrategyAttributeFilter
import controllers.helper.JsonParser
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import dao._
import models.genesis.SchedulePlan
import models.genesis.SchedulePreview
import play.api.libs.json.Json
import play.api.mvc.AbstractController
import play.api.mvc.AnyContent
import play.api.mvc.ControllerComponents
import play.api.mvc.Request
import security.LWMRole.CourseAssistant
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.SecurityActionChain
import service._

@Singleton
final class ScheduleEntryController @Inject() (
    cc: ControllerComponents,
    scheduleEntryDao: ScheduleEntryDao,
    scheduleService: ScheduleService,
    assignmentEntryDao: AssignmentEntryDao,
    timetableDao: TimetableDao,
    labworkApplicationDao: LabworkApplicationDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with AttributeFilter
    with JsonParser
    with GroupingStrategyAttributeFilter {

  def createFrom(course: UUID) =
    restrictedContext(course)(Create).asyncAction { request =>
      (for {
        plan     <- Future.fromTry(parseJson[SchedulePlan](request))
        schedule <- scheduleEntryDao.createSchedule(course, plan)
      } yield schedule).rawCreated
    }

  def preview(course: UUID, labwork: UUID) =
    restrictedContext(course)(Create).asyncAction { request =>
      generate(course, labwork)(request).jsonResult
    }

  private def generate(course: UUID, labwork: UUID)(request: Request[AnyContent]): Future[SchedulePreview] = {
    val int               = intOf(request.queryString)
    val sameSemesterIndex = boolOf(request.queryString)("considerSemesterIndex").getOrElse(true)

    for {
      strategy <- Future.fromTry(extractGroupingStrategy(request.queryString))
      _        <- scheduleEntryDao.transaction(LabworkScope.check(course, labwork))
      loading = (
        timetableDao.planOf(labwork),
        labworkApplicationDao.preferences(labwork),
        assignmentEntryDao.durations(labwork),
        scheduleEntryDao.rivalsOf(labwork, sameSemesterIndex)
      )
      timetable  <- loading._1
      applicants <- loading._2
      durations  <- loading._3
      rivals     <- loading._4
      _ = if (applicants.isEmpty) throw new Throwable("labwork applications must be set")
      _ = if (durations.isEmpty) throw new Throwable("assignment entries must be set")
    } yield scheduleService.generate(
      labwork,
      timetable,
      GroupService.groupApplicantsBy(strategy)(applicants),
      durations,
      rivals,
      int("pops"),
      int("gens"),
      int("elites")
    )
  }

  def allFromLabwork(course: UUID, labwork: UUID) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      scheduleEntryDao.ofLabwork(course, labwork).rawResult
    }

  def getFrom(course: UUID, id: UUID) =
    restrictedContext(course)(Get).asyncAction { _ =>
      scheduleEntryDao.details(course, id).rawResult(id.toString)
    }

  def deleteFrom(course: UUID, labwork: UUID, includeReportCards: Boolean) =
    restrictedContext(course)(Delete).asyncAction { _ =>
      scheduleEntryDao
        .deleteSchedule(course, labwork, includeReportCards)
        .jsonResult(n => ok(Json.obj("deleted" -> n)))
    }

  protected override def restrictedContext(restrictionId: UUID): PartialFunction[Rule, SecureContext] = {
    case Create | Delete => SecureBlock(restrictionId, List(CourseManager))
    case Get | GetAll    => SecureBlock(restrictionId, List(CourseManager, CourseEmployee, CourseAssistant))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()
}
