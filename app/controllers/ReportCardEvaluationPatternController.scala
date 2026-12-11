package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.util.Failure
import scala.util.Try

import dao._
import database.ReportCardEvaluationPatternDb
import database.ReportCardEvaluationPatternTable
import security.LWMRole.CourseManager
import models.ReportCardEvaluationPattern
import models.ReportCardEvaluationPatternProtocol
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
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
    val securedAction: SecurityActionChain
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
      import controllers.ReportCardEvaluationPatternController.courseAttribute

      all(NonSecureBlock)(request.appending(courseAttribute -> Seq(course)))
    }

  def getFrom(course: String, id: String) =
    restrictedContext(course)(Get).asyncAction { request =>
      get(id, NonSecureBlock)(request)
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
