package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure
import scala.util.Try

import dao._
import database.TimetableDb
import database.TimetableTable
import models.TimetableLike
import models.TimetableProtocol
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseAssistant
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.SecurityActionChain
import service.TimetableService

object TimetableController {
  lazy val courseAttribute  = "course"
  lazy val labworkAttribute = "labwork"
}

@Singleton
final class TimetableController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: TimetableDao,
    val blacklistDao: BlacklistDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractCRUDController[TimetableProtocol, TimetableTable, TimetableDb, TimetableLike](cc) {

  import TimetableController._
  import utils.date.DateTimeOps.LocalDateConverter

  protected implicit override val writes: Writes[TimetableLike] = TimetableLike.writes

  protected implicit override val reads: Reads[TimetableProtocol] = TimetableProtocol.reads

  def createFrom(course: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      create(NonSecureBlock)(request)
    }

  def updateFrom(course: String, id: String) =
    restrictedContext(course)(Update).asyncAction { request =>
      update(id, NonSecureBlock)(request)
    }

  def invalidateFrom(course: String, id: String) =
    restrictedContext(course)(Delete).asyncAction { request =>
      invalidate(id, NonSecureBlock)(request)
    }

  def allFrom(course: String) =
    restrictedContext(course)(GetAll).asyncAction { request =>
      import controllers.TimetableController.courseAttribute

      all(NonSecureBlock)(request.appending(courseAttribute -> Seq(course)))
    }

  def getFrom(course: String, id: String) =
    restrictedContext(course)(Get).asyncAction { request =>
      get(id, NonSecureBlock)(request)
    }

  def removeBlacklistFrom(course: String, timetableId: String, blacklistId: String) =
    restrictedContext(course)(Delete).asyncAction { implicit request =>
      (for {
        tid       <- timetableId.uuidF
        bid       <- blacklistId.uuidF
        timetable <- TimetableService.removeBlacklistFromTimetable(blacklistDao, abstractDao)(bid, tid)
        atomic = isAtomic(default = true)
        tt <-
          if (atomic)
            abstractDao.getSingle(timetable._1.id, atomic)
          else
            Future.successful(Some(timetable._1))
        if tt.isDefined
      } yield tt.get).jsonResult
    }

  protected override def makeTableFilter(attribute: String, value: String): Try[TableFilterPredicate] =
    (attribute, value) match {
      case (`courseAttribute`, c)  => c.makeCourseFilter
      case (`labworkAttribute`, l) => l.makeLabworkFilter
      case _                       => Failure(new Throwable(s"Unknown attribute $attribute"))
    }

  protected override def toDbModel(protocol: TimetableProtocol, existingId: Option[UUID]): TimetableDb =
    TimetableDb(
      protocol.labwork,
      protocol.entries,
      protocol.start.sqlDate,
      protocol.localBlacklist,
      id = existingId.getOrElse(UUID.randomUUID)
    )

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Get                      => SecureBlock(restrictionId, List(CourseManager, CourseEmployee, CourseAssistant))
    case GetAll                   => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
    case Create | Update | Delete => SecureBlock(restrictionId, List(CourseManager))
  }
}
