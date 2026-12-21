package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper.JsonParser
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import dao.TimetableDao
import database.BlacklistDb
import database.TimetableDb
import models.BlacklistProtocol
import models.TimetableProtocol
import play.api.mvc.AbstractController
import play.api.mvc.AnyContent
import play.api.mvc.ControllerComponents
import play.api.mvc.Request
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.SecurityActionChain
import utils.date.DateTimeOps.LocalDateConverter
import utils.date.DateTimeOps.LocalTimeConverter

@Singleton
final class TimetableController @Inject() (
    cc: ControllerComponents,
    timetableDao: TimetableDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with JsonParser {

  def getFrom(course: String, labwork: UUID) =
    restrictedContext(course)(Get).asyncAction { _ =>
      timetableDao.ofLabwork(UUID.fromString(course), labwork).rawResult
    }

  def createFrom(course: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      timetable(request, UUID.randomUUID).flatMap(timetableDao.createIn(UUID.fromString(course), _)).rawCreated
    }

  def updateFrom(course: String, id: UUID) =
    restrictedContext(course)(Update).asyncAction { request =>
      timetable(request, id).flatMap(timetableDao.updateIn(UUID.fromString(course), _)).rawResult
    }

  def removeBlacklistFrom(course: String, id: UUID, blacklist: UUID) =
    restrictedContext(course)(Delete).asyncAction { _ =>
      timetableDao.removeBlacklist(UUID.fromString(course), id, blacklist).rawResult
    }

  def addBlacklistTo(course: String, id: UUID) =
    restrictedContext(course)(Create).asyncAction { request =>
      blacklist(request, UUID.randomUUID).flatMap(timetableDao.addBlacklist(UUID.fromString(course), id, _)).rawCreated
    }

  def updateBlacklistIn(course: String, id: UUID, blacklist: UUID) =
    restrictedContext(course)(Update).asyncAction { request =>
      this.blacklist(request, blacklist).flatMap(timetableDao.updateBlacklist(UUID.fromString(course), id, _)).rawResult
    }

  private def blacklist(request: Request[AnyContent], id: UUID): Future[BlacklistDb] =
    Future
      .fromTry(parseJson[BlacklistProtocol](request))
      .map(p => BlacklistDb(p.label, p.date.sqlDate, p.start.sqlTime, p.end.sqlTime, p.global, id = id))

  private def timetable(request: Request[AnyContent], id: UUID): Future[TimetableDb] =
    Future
      .fromTry(parseJson[TimetableProtocol](request))
      .map(p => TimetableDb(p.labwork, p.entries, p.start.sqlDate, p.localBlacklist, id = id))

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Get                      => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
    case Create | Update | Delete => SecureBlock(restrictionId, List(CourseManager))
  }
}
