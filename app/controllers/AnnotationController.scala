package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.TableFilter.courseFilter
import dao.helper.TableFilter.idFilter
import dao.AnnotationDao
import dao.AuthorityDao
import dao.ReportCardEntryDao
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
import play.api.mvc.Result
import security.LWMRole.CourseAssistant
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.SecurityActionChain
import slick.jdbc.PostgresProfile.api._

object AnnotationController {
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
    reportCardEntryDao: ReportCardEntryDao,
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

  protected override def contextFrom = forbiddenAction()

  def fromReportCardEntry(course: String, reportCardEntry: String) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      (for {
        courseId    <- course.uuidF
        entryId     <- reportCardEntry.uuidF
        annotations <- abstractDao.ofReportCardEntry(courseId, entryId)
      } yield annotations).rawResult(reportCardEntry)
    }

  def createFrom(course: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      for {
        courseId <- course.uuidF
        entry    <- Future.fromTry(parseJson(request)(using reads)).map(_.reportCardEntry)
        entries = reportCardEntryDao.count(List(idFilter(entry), courseFilter(courseId)))
        result <- ifFound(entries, entry)(create(NonSecureBlock)(request))
      } yield result
    }

  def updateFrom(course: String, id: String) =
    restrictedContext(course)(Update).asyncAction { request =>
      ifInCourse(course, id)(update(id, NonSecureBlock)(request))
    }

  def invalidateFrom(course: String, id: String) =
    restrictedContext(course)(Delete).asyncAction { request =>
      ifInCourse(course, id)(invalidate(id, NonSecureBlock)(request))
    }

  private def ifInCourse(course: String, id: String)(result: => Future[Result]) =
    for {
      courseId     <- course.uuidF
      annotationId <- id.uuidF
      annotations = abstractDao.count(
        List[TableFilterPredicate](_.id === annotationId, _.reportCardEntryFk.filter(_.memberOfCourse(courseId)).exists)
      )
      result <- ifFound(annotations, annotationId)(result)
    } yield result
}
