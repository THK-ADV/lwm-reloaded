package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext

import controllers.helper.JsonParser
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import dao.AssignmentEntryDao
import models.AssignmentEntryProtocol
import play.api.libs.functional.syntax._
import play.api.libs.json._
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.SecurityActionChain

@Singleton
final class AssignmentEntryController @Inject() (
    cc: ControllerComponents,
    assignmentEntryDao: AssignmentEntryDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with JsonParser {

  def allFrom(course: UUID, labwork: UUID) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      assignmentEntryDao.ofLabwork(course, labwork).rawResult
    }

  def createFrom(course: UUID) =
    restrictedContext(course)(Create).asyncAction { request =>
      parseJson[AssignmentEntryProtocol](request)
        .flatMap(assignmentEntryDao.createIn(course, _))
        .rawCreated
    }

  def updateFrom(course: UUID, id: UUID) =
    restrictedContext(course)(Update).asyncAction { request =>
      parseJson[AssignmentEntryProtocol](request)
        .flatMap(assignmentEntryDao.updateIn(course, id, _))
        .rawResult
    }

  def takeover(course: UUID) =
    restrictedContext(course)(Create).asyncAction { request =>
      (for {
        (source, target) <- parseJson(request)(
          using (__ \ "srcLabwork").read[UUID].and((__ \ "destLabwork").read[UUID]).tupled
        )
        entries <- assignmentEntryDao.takeover(course, source, target)
      } yield entries).rawCreated
    }

  def deleteFrom(course: UUID, id: UUID) =
    restrictedContext(course)(Delete).asyncAction { _ =>
      assignmentEntryDao.removeFrom(course, id).jsonResult(_ => ok(Json.obj("id" -> id)))
    }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()

  protected override def restrictedContext(restrictionId: UUID): PartialFunction[Rule, SecureContext] = {
    case Create | Update | Delete => SecureBlock(restrictionId, List(CourseManager))
    case GetAll                   => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
  }
}
