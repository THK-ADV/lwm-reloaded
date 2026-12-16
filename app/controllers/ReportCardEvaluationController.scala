package controllers

import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext

import dao._
import database.ReportCardEvaluationDb
import database.ReportCardEvaluationTable
import models._
import play.api.libs.json._
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.LWMRole.God
import security.SecurityActionChain
import service.sheet._
import utils.Ops.whenNonEmpty

object ReportCardEvaluationController {
  import utils.date.DateTimeOps.LocalDateTimeConverter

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
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractQueryController[ReportCardEvaluationTable, ReportCardEvaluationDb, ReportCardEvaluationLike](cc)
    with FileStreamResult {

  protected implicit override val writes: Writes[ReportCardEvaluationLike] = ReportCardEvaluationLike.writes

  def createFrom(course: String, labwork: String) =
    restrictedContext(course)(Create).asyncAction { _ =>
      (for {
        courseId  <- course.uuidF
        labworkId <- labwork.uuidF
        results   <- abstractDao.evaluate(courseId, labworkId)
      } yield results).rawResult
    }

  def allFrom(course: String, labwork: String) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      (for {
        courseId  <- course.uuidF
        labworkId <- labwork.uuidF
        results   <- abstractDao.results(courseId, labworkId)
      } yield results).rawResult
    }

  def renderEvaluationSheet(course: String, labwork: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      for {
        courseId  <- course.uuidF
        labworkId <- labwork.uuidF
        rows      <- whenNonEmpty(abstractDao.graduates(courseId, labworkId))(() => "no graduates found")
        token = request.userToken if token.isDefined
      } yield toResult(
        ExaminationOfficeExport.createSheet(rows.map(_._2), rows.head._1, token.get.firstName, token.get.lastName)
      )
    }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Create => SecureBlock(restrictionId, List(CourseManager))
    case GetAll => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
    case _      => PartialSecureBlock(List(God))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()
}
