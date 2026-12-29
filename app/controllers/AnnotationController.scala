package controllers

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import logger.AccessLoggingAction.log
import controllers.helper._
import dao.helper.TableFilter.courseFilter
import dao.helper.TableFilter.idFilter
import dao.AnnotationDao
import dao.ReportCardEntryDao
import database.AnnotationDb
import database.AnnotationTable
import models.AnnotationProtocol
import play.api.libs.json.Json
import play.api.mvc.AbstractController
import play.api.mvc.Action
import play.api.mvc.AnyContent
import play.api.mvc.ControllerComponents
import play.api.mvc.Request
import play.api.mvc.Result
import security.LWMRole.Admin
import security.LWMRole.CourseAssistant
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.SecurityActionChain
import slick.jdbc.PostgresProfile.api._
import utils.Ops.OptionOps

class AnnotationController @Inject() (
    cc: ControllerComponents,
    annotationDao: AnnotationDao,
    reportCardEntryDao: ReportCardEntryDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with RequestOps
    with JsonParser {

  def fromReportCardEntry(course: UUID, reportCardEntry: UUID) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      annotationDao.ofReportCardEntry(course, reportCardEntry).rawResult(reportCardEntry.toString)
    }

  def createFrom(course: UUID) =
    restrictedContext(course)(Create).asyncAction(log { request =>
      parseJson[AnnotationProtocol](request).flatMap { protocol =>
        if (request.currentUser.exists(_.id == protocol.author)) {
          val entry = protocol.reportCardEntry
          ifFound(reportCardEntryDao.count(List(idFilter(entry), courseFilter(course))), entry)(
            annotationDao.create(annotation(protocol, UUID.randomUUID)).map(_.toUniqueEntity).created
          )
        } else Future.successful(Forbidden(Json.obj("message" -> "the author must be the current user")))
      }
    })

  def updateFrom(course: UUID, id: UUID) =
    ownIn(course, id)(Update) { request =>
      parseJson[AnnotationProtocol](request)
        .flatMap(p => annotationDao.update(annotation(p, id)))
        .map(_.toUniqueEntity)
        .jsonResult
    }

  def deleteFrom(course: UUID, id: UUID) =
    ownIn(course, id)(Delete)(_ => annotationDao.delete(id).map(_.toUniqueEntity).jsonResult)

  private def annotation(p: AnnotationProtocol, id: UUID) =
    AnnotationDb(p.reportCardEntry, p.author, p.message, id = id)

  /** Only the author and admins change an annotation of the course. */
  private def ownIn(course: UUID, id: UUID)(
      rule: Rule
  )(block: Request[AnyContent] => Future[Result]): Action[AnyContent] =
    restrictedContext(course)(rule).asyncAction(log { request =>
      request.currentUser.toFuture.flatMap { user =>
        val own = annotationDao.count(
          List[AnnotationTable => Rep[Boolean]](
            _.id === id,
            _.reportCardEntryFk.filter(_.memberOfCourse(course)).exists,
            a => a.user === user.id || user.isAuthorized(None, List(Admin))
          )
        )
        ifFound(own, id)(block(request))
      }
    })

  protected override def restrictedContext(restrictionId: UUID): PartialFunction[Rule, SecureContext] = {
    case _ => SecureBlock(restrictionId, List(CourseAssistant, CourseEmployee, CourseManager))
  }
}
