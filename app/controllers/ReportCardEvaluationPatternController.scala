package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure
import scala.util.Try

import dao._
import dao.helper.TableFilter.courseFilter
import dao.helper.TableFilter.idFilter
import database.ReportCardEvaluationPatternDb
import database.ReportCardEvaluationPatternTable
import security.LWMRole.CourseManager
import models.ReportCardEvaluationPattern
import models.ReportCardEvaluationPatternProtocol
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import play.api.mvc.Result
import security.SecurityActionChain

object ReportCardEvaluationPatternController {
  lazy val courseAttribute    = "course"
  lazy val labworkAttribute   = "labwork"
  lazy val entryTypeAttribute = "entryType"
}

@Singleton
final class ReportCardEvaluationPatternController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: ReportCardEvaluationPatternDao,
    labworkDao: LabworkDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractCRUDController[
      ReportCardEvaluationPatternProtocol,
      ReportCardEvaluationPatternTable,
      ReportCardEvaluationPatternDb,
      ReportCardEvaluationPattern
    ](cc) {

  protected implicit override val writes: Writes[ReportCardEvaluationPattern] = ReportCardEvaluationPattern.writes

  protected implicit override val reads: Reads[ReportCardEvaluationPatternProtocol] =
    ReportCardEvaluationPatternProtocol.reads

  def createFrom(course: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      for {
        courseId <- course.uuidF
        protocol <- Future.fromTry(parseJson(request))
        labworks = labworkDao.count(List(idFilter(protocol.labwork), LabworkDao.courseFilter(courseId)))
        result <- ifFound(labworks, protocol.labwork)(create(NonSecureBlock)(request))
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
      courseId  <- course.uuidF
      patternId <- id.uuidF
      result    <- ifFound(abstractDao.count(List(idFilter(patternId), courseFilter(courseId))), patternId)(result)
    } yield result

  def allFrom(course: String) =
    restrictedContext(course)(GetAll).asyncAction { request =>
      import controllers.ReportCardEvaluationPatternController.courseAttribute

      all(NonSecureBlock)(request.appending(courseAttribute -> Seq(course)))
    }

  protected override def makeTableFilter(attribute: String, value: String): Try[TableFilterPredicate] = {
    import ReportCardEvaluationPatternController._

    (attribute, value) match {
      case (`courseAttribute`, c)    => c.makeCourseFilter
      case (`labworkAttribute`, l)   => l.makeLabworkFilter
      case (`entryTypeAttribute`, e) => e.makeEntryTypeFilter
      case _                         => Failure(new Throwable(s"Unknown attribute $attribute"))
    }
  }

  protected override def toDbModel(
      protocol: ReportCardEvaluationPatternProtocol,
      existingId: Option[UUID]
  ): ReportCardEvaluationPatternDb =
    ReportCardEvaluationPatternDb(
      protocol.labwork,
      protocol.entryType,
      protocol.min,
      protocol.property.toString,
      id = existingId.getOrElse(UUID.randomUUID)
    )

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case _ => SecureBlock(restrictionId, List(CourseManager))
  }
}
