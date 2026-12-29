package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext

import logger.AccessLoggingAction.log
import controllers.helper._
import dao.helper.TableFilter.courseFilter
import dao.helper.TableFilter.idFilter
import dao.ReportCardEntryDao
import dao.ReportCardRescheduledDao
import database.ReportCardRescheduledDb
import models.ReportCardRescheduledProtocol
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.SecurityActionChain
import utils.date.DateTimeOps._
import utils.Ops.OptionOps

@Singleton
final class ReportCardRescheduledController @Inject() (
    cc: ControllerComponents,
    rescheduledDao: ReportCardRescheduledDao,
    reportCardEntryDao: ReportCardEntryDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with JsonParser {

  def createFrom(course: UUID) =
    restrictedContext(course)(Create).asyncAction(log { request =>
      parseJson[ReportCardRescheduledProtocol](request).flatMap { p =>
        val entry      = p.reportCardEntry
        val reschedule =
          ReportCardRescheduledDb(entry, p.date.sqlDate, p.start.sqlTime, p.end.sqlTime, p.room, p.reason)

        ifFound(reportCardEntryDao.count(List(idFilter(entry), courseFilter(course))), entry)((for {
          _      <- rescheduledDao.create(reschedule)
          saved  <- rescheduledDao.getSingle(reschedule.id)
          result <- saved.toFuture
        } yield result).created)
      }
    })

  protected override def restrictedContext(restrictionId: UUID): PartialFunction[Rule, SecureContext] = {
    case Create => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
  }
}
