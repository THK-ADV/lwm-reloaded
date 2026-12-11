package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure
import scala.util.Try

import dao._
import dao.helper.TableFilter
import database.ReportCardEvaluationDb
import database.ReportCardEvaluationTable
import models._
import play.api.libs.json._
import play.api.mvc.ControllerComponents
import play.api.mvc.Result
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.LWMRole.God
import security.LWMRole.StudentRole
import security.SecurityActionChain
import service.sheet._
import utils.Ops

object ReportCardEvaluationController {
  import utils.date.DateTimeOps.LocalDateTimeConverter

  lazy val courseAttribute  = "course"
  lazy val labworkAttribute = "labwork"
  lazy val studentAttribute = "student"

  def toDb(eval: ReportCardEvaluation): ReportCardEvaluationDb =
    ReportCardEvaluationDb(
      eval.student,
      eval.labwork,
      eval.label,
      eval.bool,
      eval.int,
      eval.lastModified.timestamp,
      None,
      eval.id
    )
}

@Singleton
final class ReportCardEvaluationController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: ReportCardEvaluationDao,
    val reportCardEntryDao: ReportCardEntryDao,
    val reportCardEvaluationPatternDao: ReportCardEvaluationPatternDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractCRUDController[
      ReportCardEvaluationProtocol,
      ReportCardEvaluationTable,
      ReportCardEvaluationDb,
      ReportCardEvaluationLike
    ](cc)
    with FileStreamResult {

  import TableFilter.labworkFilter
  import TableFilter.userFilter
  import controllers.ReportCardEvaluationController._
  import service.ReportCardEvaluationService._

  def get(student: String) =
    contextFrom(Get).asyncAction { request =>
      all(NonSecureBlock)(request.appending(studentAttribute -> Seq(student)))
    }

  def createFrom(course: String, labwork: String) =
    restrictedContext(course)(Create).asyncAction { implicit request =>
      (for {
        labworkId <- labwork.uuidF
        patterns  <- Ops.when(reportCardEvaluationPatternDao.get(List(labworkFilter(labworkId)), atomic = false))(
          _.nonEmpty
        )(() => "no eval pattern defined")
        cards    <- reportCardEntryDao.get(List(labworkFilter(labworkId)), atomic = false)
        existing <- abstractDao.get(List(labworkFilter(labworkId)), atomic = false)
        evals = evaluateDeltas(cards.toList, patterns.toList, existing.toList).map(toDb)
        _ <- abstractDao.createOrUpdateMany(evals)

        atomic = extractAttributes(request.queryString, defaultAtomic = false)._2.atomic
        evaluations <- abstractDao.get(List(labworkFilter(labworkId)), atomic)
      } yield evaluations).jsonResult
    }

  def allFrom(course: String, labwork: String) =
    restrictedContext(course)(GetAll).asyncAction { request =>
      all(NonSecureBlock)(request.appending(courseAttribute -> Seq(course), labworkAttribute -> Seq(labwork)))
    }

  def invalidateFromStudent(course: String, labwork: String, student: String) =
    restrictedContext(course)(Delete).asyncAction { _ =>
      for {
        labworkId <- labwork.uuidF
        studentId <- student.uuidF
        result    <- delete(List(labworkFilter(labworkId), userFilter(studentId)))
      } yield result
    }

  def invalidateFromLabwork(course: String, labwork: String) =
    restrictedContext(course)(Delete).asyncAction { _ =>
      for {
        labworkId <- labwork.uuidF
        result    <- delete(List(labworkFilter(labworkId)))
      } yield result
    }

  def updateFrom(course: String, labwork: String, id: String) =
    restrictedContext(course)(Update).asyncAction { request =>
      update(id, NonSecureBlock)(request)
    }

  def renderEvaluationSheet(course: String, labwork: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      import utils.Ops.whenNonEmpty

      for {
        labworkId <- labwork.uuidF
        allEvals  <- whenNonEmpty(abstractDao.get(List(labworkFilter(labworkId))))(() => "no evaluations found")
        allEvals0 = allEvals.map(_.asInstanceOf[ReportCardEvaluationAtom])
        labwork   = allEvals0.head.labwork
        token     = request.userToken if token.isDefined
        sheet     = ExaminationOfficeExport.createSheet(allEvals0, labwork, token.get.firstName, token.get.lastName)
      } yield toResult(sheet)
    }

  private def delete(list: List[TableFilterPredicate]): Future[Result] = {
    (for {
      existing <- abstractDao.get(list, atomic = false)
      deleted  <- abstractDao.invalidateMany(existing.map(_.id).toList)
    } yield deleted.map(_.toUniqueEntity)).jsonResult
  }

  protected implicit override val writes: Writes[ReportCardEvaluationLike] = ReportCardEvaluationLike.writes

  protected implicit override val reads: Reads[ReportCardEvaluationProtocol] = ReportCardEvaluationProtocol.reads

  protected override def makeTableFilter(attribute: String, value: String): Try[TableFilterPredicate] = {
    import ReportCardEvaluationController._

    (attribute, value) match {
      case (`courseAttribute`, c)  => c.makeCourseFilter
      case (`labworkAttribute`, l) => l.makeLabworkFilter
      case (`studentAttribute`, s) => s.makeUserFilter
      case _                       => Failure(new Throwable(s"Unknown attribute $attribute"))
    }
  }

  protected override def toDbModel(
      protocol: ReportCardEvaluationProtocol,
      existingId: Option[UUID]
  ): ReportCardEvaluationDb =
    ReportCardEvaluationDb(
      protocol.student,
      protocol.labwork,
      protocol.label,
      protocol.bool,
      protocol.int,
      id = existingId.getOrElse(UUID.randomUUID)
    )

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Create | Get | Delete | Update => SecureBlock(restrictionId, List(CourseManager))
    case GetAll                         => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get => PartialSecureBlock(List(StudentRole))
    case _   => PartialSecureBlock(List(God))
  }
}
