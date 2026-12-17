package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext

import controllers.helper.RequestOps
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import controllers.helper.Secured
import dao.AuthorityDao
import dao.ReportCardEvaluationDao
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.SecurityActionChain
import service.sheet.ExaminationOfficeExport
import service.sheet.FileStreamResult
import utils.Ops.whenNonEmpty

@Singleton
final class ReportCardEvaluationController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    evaluationDao: ReportCardEvaluationDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with Secured
    with SecureControllerContext
    with ResultOps
    with RequestOps
    with FileStreamResult {

  def createFrom(course: UUID, labwork: UUID) =
    restrictedContext(course.toString)(Create).asyncAction(_ => evaluationDao.evaluate(course, labwork).rawResult)

  def allFrom(course: UUID, labwork: UUID) =
    restrictedContext(course.toString)(GetAll).asyncAction(_ => evaluationDao.results(course, labwork).rawResult)

  def renderEvaluationSheet(course: UUID, labwork: UUID) =
    restrictedContext(course.toString)(Create).asyncAction { request =>
      for {
        rows <- whenNonEmpty(evaluationDao.graduates(course, labwork))(() => "no graduates found")
        token = request.userToken if token.isDefined
      } yield toResult(
        ExaminationOfficeExport.createSheet(rows.map(_._2), rows.head._1, token.get.firstName, token.get.lastName)
      )
    }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Create => SecureBlock(restrictionId, List(CourseManager))
    case GetAll => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()
}
