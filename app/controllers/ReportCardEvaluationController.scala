package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper.JsonParser
import controllers.helper.RequestOps
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import dao.ReportCardEvaluationDao
import models.RawJson
import models.SharedRules
import play.api.libs.json.Json
import play.api.mvc.AbstractController
import play.api.mvc.AnyContent
import play.api.mvc.ControllerComponents
import play.api.mvc.Request
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.SecurityActionChain
import service.sheet.ExaminationOfficeExport
import service.sheet.FileStreamResult
import utils.Ops.whenNonEmpty
import utils.Ops.OptionOps

@Singleton
final class ReportCardEvaluationController @Inject() (
    cc: ControllerComponents,
    evaluationDao: ReportCardEvaluationDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with RequestOps
    with JsonParser
    with FileStreamResult {

  def rules(course: UUID, semester: UUID) =
    restrictedContext(course.toString)(Get).asyncAction(_ => evaluationDao.rules(course, semester).rawResult)

  def updateRules(course: UUID) =
    restrictedContext(course.toString)(Update).asyncAction { request =>
      Future
        .fromTry(parseJson[SharedRules](request))
        .flatMap(shared => evaluationDao.updateRules(course, shared.labworks, shared.rules))
        .jsonResult(updated => ok(Json.obj("labworks" -> updated)))
    }

  def preview(course: UUID) =
    restrictedContext(course.toString)(Get).asyncAction { request =>
      withEvaluator(request)((shared, evaluator) =>
        evaluationDao.preview(course, shared.labworks, shared.rules, evaluator)
      )
    }

  def createFrom(course: UUID, overwrite: Boolean) =
    restrictedContext(course.toString)(Create).asyncAction { request =>
      withEvaluator(request)((shared, evaluator) =>
        evaluationDao.evaluate(course, shared.labworks, shared.rules, overwrite, evaluator)
      )
    }

  def allFrom(course: UUID, labwork: UUID) =
    restrictedContext(course.toString)(GetAll).asyncAction(_ => evaluationDao.results(course, labwork).rawResult)

  def decide(course: UUID, labwork: UUID, student: UUID) =
    decision(course, student) { request =>
      for {
        json    <- Future.fromTry(unwrap(request))
        passed  <- Future.fromTry(asTry((json \ "passed").validate[Boolean]))
        results <- evaluationDao.decide(course, labwork, student, passed)
      } yield results
    }

  def withdraw(course: UUID, labwork: UUID, student: UUID) =
    decision(course, student)(_ => evaluationDao.withdraw(course, labwork, student))

  def renderEvaluationSheet(course: UUID, labwork: UUID) =
    restrictedContext(course.toString)(Create).asyncAction { request =>
      for {
        rows <- whenNonEmpty(evaluationDao.graduates(course, labwork))(() => "no graduates found")
        token = request.userToken if token.isDefined
      } yield toResult(
        ExaminationOfficeExport.createSheet(
          rows.map(_._2),
          rows.head._1,
          token.get.profile.firstname,
          token.get.profile.lastname
        )
      )
    }

  private def withEvaluator(request: Request[AnyContent])(f: (SharedRules, UUID) => Future[RawJson]) =
    (for {
      shared <- Future.fromTry(parseJson[SharedRules](request))
      user   <- request.currentUser.toFuture
      result <- f(shared, user.id)
    } yield result).rawResult

  /** Nobody decides on their own result. */
  private def decision(course: UUID, student: UUID)(f: Request[AnyContent] => Future[RawJson]) =
    restrictedContext(course.toString)(Update).asyncAction { request =>
      if (request.currentUser.exists(_.id != student)) f(request).rawResult else Future.successful(Forbidden)
    }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case GetAll => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
    case _      => SecureBlock(restrictionId, List(CourseManager))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()
}
