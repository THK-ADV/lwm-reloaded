package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import logger.AccessLoggingAction.log
import controllers.helper._
import dao.LabworkDao
import database.LabworkDb
import models.LabworkProtocol
import models.RawJson
import play.api.mvc.AbstractController
import play.api.mvc.AnyContent
import play.api.mvc.ControllerComponents
import play.api.mvc.Request
import security.LWMRole._
import security.SecurityActionChain
import utils.date.DateTimeOps.LocalDateTimeConverter
import utils.Ops.OptionOps

@Singleton
final class LabworkController @Inject() (
    cc: ControllerComponents,
    labworkDao: LabworkDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with RequestOps
    with JsonParser {

  def createFrom(course: UUID) =
    restrictedContext(course)(Create).asyncAction(log { request =>
      save(request, course, UUID.randomUUID)(labworkDao.create).rawCreated
    })

  def updateFrom(course: UUID, id: UUID) =
    restrictedContext(course)(Update).asyncAction(log { request =>
      save(request, course, id)(labworkDao.update).rawResult
    })

  /** The course of the path counts, because it is the one the user is authorized for. */
  private def save(request: Request[AnyContent], course: UUID, id: UUID)(
      action: LabworkDb => Future[LabworkDb]
  ): Future[RawJson] =
    for {
      p <- parseJson[LabworkProtocol](request)
      now = LocalDateTime.now.timestamp
      _       <- action(LabworkDb(p.label, p.description, p.semester, course, p.degree, p.subscribable, p.published, now, id))
      details <- labworkDao.details(course, id)
      json    <- details.toFuture
    } yield json

  def allFrom(course: UUID, semester: Option[UUID]) =
    restrictedContext(course)(GetAll).asyncAction { request =>
      // Assistants see the labworks, but not how many students applied.
      val withApplications =
        request.currentUser.exists(_.isAuthorized(Some(course), List(CourseManager, CourseEmployee)))
      labworkDao.ofCourse(course, semester, withApplications).rawResult
    }

  def getFrom(course: UUID, id: UUID) =
    restrictedContext(course)(Get).asyncAction { _ =>
      labworkDao.details(course, id).rawResult(id.toString)
    }

  protected override def restrictedContext(restrictionId: UUID): PartialFunction[Rule, SecureContext] = {
    case Create | Update => SecureBlock(restrictionId, List(CourseManager))
    case GetAll | Get    => SecureBlock(restrictionId, List(CourseAssistant, CourseManager, CourseEmployee))
  }
}
