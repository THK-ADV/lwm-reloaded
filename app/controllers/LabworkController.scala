package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.Future

import dao._
import database.LabworkDb
import database.LabworkTable
import logger.AccessLoggingAction.log
import models._
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.Action
import play.api.mvc.AnyContent
import play.api.mvc.ControllerComponents
import play.api.mvc.Request
import security.LWMRole._
import security.SecurityActionChain
import utils.Ops.OptionOps

@Singleton
final class LabworkController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: LabworkDao,
    val securedAction: SecurityActionChain
) extends AbstractCRUDController[LabworkProtocol, LabworkTable, LabworkDb, LabworkLike](cc) {

  import scala.concurrent.ExecutionContext.Implicits.global

  protected implicit override val writes: Writes[LabworkLike] = LabworkLike.writes

  protected implicit override val reads: Reads[LabworkProtocol] = LabworkProtocol.reads

  def createFrom(course: UUID) =
    restrictedContext(course.toString)(Create).asyncAction(log { request =>
      save(course, None, abstractDao.create)(request).rawCreated
    })

  def updateFrom(course: UUID, id: UUID) =
    restrictedContext(course.toString)(Update).asyncAction(log { request =>
      save(course, Some(id), abstractDao.update)(request).rawResult
    })

  /** The course of the path counts, because it is the one the user is authorized for. */
  private def save(course: UUID, id: Option[UUID], action: LabworkDb => Future[LabworkDb])(
      request: Request[AnyContent]
  ): Future[RawJson] =
    for {
      protocol <- Future.fromTry(parseJson[LabworkProtocol](request))
      labwork  <- action(toDbModel(protocol.copy(course = course), id))
      details  <- abstractDao.details(course, labwork.id)
      json     <- details.toFuture
    } yield json

  def allFrom(course: UUID, semester: Option[UUID]) =
    restrictedContext(course.toString)(GetAll).asyncAction { request =>
      // Assistants see the labworks, but not how many students applied.
      val withApplications =
        request.currentUser.exists(_.isAuthorized(Some(course), List(CourseManager, CourseEmployee)))
      abstractDao.ofCourse(course, semester, withApplications).rawResult
    }

  def getFrom(course: UUID, id: UUID) =
    restrictedContext(course.toString)(Get).asyncAction { _ =>
      abstractDao.details(course, id).rawResult(id.toString)
    }

  def invalidateFrom(course: String, id: String): Action[AnyContent] =
    restrictedContext(course)(Delete).asyncAction { request =>
      invalidate(id, NonSecureBlock)(request)
    }

  protected override def toDbModel(protocol: LabworkProtocol, existingId: Option[UUID]): LabworkDb = {
    import utils.date.DateTimeOps.LocalDateTimeConverter
    LabworkDb(
      protocol.label,
      protocol.description,
      protocol.semester,
      protocol.course,
      protocol.degree,
      protocol.subscribable,
      protocol.published,
      LocalDateTime.now.timestamp,
      None,
      existingId.getOrElse(UUID.randomUUID)
    )
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case _ => PartialSecureBlock(List(God))
  }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Create | Update => SecureBlock(restrictionId, List(CourseManager))
    case GetAll | Get    => SecureBlock(restrictionId, List(CourseAssistant, CourseManager, CourseEmployee))
    case Delete          => PartialSecureBlock(List(God))
  }
}
