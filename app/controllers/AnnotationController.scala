package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure
import scala.util.Success

import dao.AnnotationDao
import dao.AuthorityDao
import database.AnnotationDb
import database.AnnotationTable
import models.AnnotationLike
import models.AnnotationLike.Annotation
import models.AnnotationLike.AnnotationAtom
import models.AnnotationProtocol
import models.User
import play.api.libs.functional.syntax._
import play.api.libs.json._
import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseAssistant
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.LWMRole.StudentRole
import security.SecurityActionChain

object AnnotationController {
  lazy val courseAttribute          = "course"
  lazy val labworkAttribute         = "labwork"
  lazy val studentAttribute         = "student"
  lazy val systemIdAttribute        = "systemId"
  lazy val authorAttribute          = "author"
  lazy val reportCardEntryAttribute = "reportCardEntry"

  implicit def annotationWrites: Writes[Annotation] =
    (JsPath \ "reportCardEntry")
      .write[UUID]
      .and((JsPath \ "author").write[UUID])
      .and((JsPath \ "message").write[String])
      .and((JsPath \ "lastModified").write[LocalDateTime](using utils.date.DateTimeJsonFormatter.writeLocalDateTime))
      .and((JsPath \ "id").write[UUID])(Tuple.fromProductTyped[Annotation])

  implicit def annotationAtomWrites: Writes[AnnotationAtom] =
    (JsPath \ "reportCardEntry")
      .write[UUID]
      .and((JsPath \ "author").write[User](using User.writes))
      .and((JsPath \ "message").write[String])
      .and((JsPath \ "lastModified").write[LocalDateTime](using utils.date.DateTimeJsonFormatter.writeLocalDateTime))
      .and((JsPath \ "id").write[UUID])(Tuple.fromProductTyped[AnnotationAtom])

  implicit def annotationLikeWrites: Writes[AnnotationLike] = {
    case normal: Annotation   => Json.toJson(normal)(using annotationWrites)
    case atom: AnnotationAtom => Json.toJson(atom)(using annotationAtomWrites)
  }

  implicit def protocolReads: Reads[AnnotationProtocol] = Json.reads[AnnotationProtocol]
}

class AnnotationController @Inject() (
    cc: ControllerComponents,
    val abstractDao: AnnotationDao,
    val authorityDao: AuthorityDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractCRUDController[AnnotationProtocol, AnnotationTable, AnnotationDb, AnnotationLike](cc) {

  import AnnotationController._

  protected implicit override val writes: Writes[AnnotationLike] = annotationLikeWrites

  protected implicit override val reads: Reads[AnnotationProtocol] = protocolReads

  protected override def toDbModel(protocol: AnnotationProtocol, existingId: Option[UUID]) =
    AnnotationDb(
      protocol.reportCardEntry,
      protocol.author,
      protocol.message,
      id = existingId.getOrElse(UUID.randomUUID)
    )

  protected override def restrictedContext(restrictionId: String) = {
    case _ => SecureBlock(restrictionId, List(CourseAssistant, CourseEmployee, CourseManager))
  }

  protected override def contextFrom = {
    case GetAll => PartialSecureBlock(List(StudentRole))
  }

  def forStudent(labwork: String) =
    contextFrom(GetAll).asyncAction { request =>
      import utils.Ops.OptionOps

      for {
        systemId    <- Future.fromTry(request.systemId.toTry("No User ID found in request"))
        annotations <- all(NonSecureBlock)(
          request.appending(systemIdAttribute -> Seq(systemId), labworkAttribute -> Seq(labwork))
        )
      } yield annotations
    }

  def allFrom(course: String) =
    restrictedContext(course)(GetAll).asyncAction { request =>
      all(NonSecureBlock)(request.appending(courseAttribute -> Seq(course)))
    }

  def countFrom(course: String) =
    restrictedContext(course)(GetAll).asyncAction { request =>
      count(NonSecureBlock)(request.appending(courseAttribute -> Seq(course)))
    }

  def getFrom(course: String, id: String) =
    restrictedContext(course)(Get).asyncAction { request =>
      get(id, NonSecureBlock)(request)
    }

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

  protected override def makeTableFilter(attribute: String, value: String) = {
    import dao.helper.TableFilter._

    (attribute, value) match {
      case (`reportCardEntryAttribute`, reportCardEntry) => reportCardEntry.uuid.map(reportCardEntryFilter)
      case (`courseAttribute`, course)                   => course.uuid.map(courseByReportCardEntryFilter)
      case (`labworkAttribute`, labwork)                 => labwork.uuid.map(labworkByReportCardEntryFilter)
      case (`studentAttribute`, student)                 => student.uuid.map(userByReportCardEntryFilter)
      case (`systemIdAttribute`, systemId)               => Success(systemIdByReportCardEntryFilter(systemId))
      case (`authorAttribute`, author)                   => author.uuid.map(userFilter)
      case _                                             => Failure(new Throwable(s"Unknown attribute $attribute"))
    }
  }
}
