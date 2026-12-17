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
import controllers.helper.Secured
import dao.helper.NoEntityFound
import dao.helper.TableFilter.courseFilter
import dao.helper.TableFilter.idFilter
import dao.helper.TableFilter.labworkFilter
import dao.helper.TableFilter.userFilter
import dao.AuthorityDao
import dao.LabworkApplicationDao
import dao.LabworkScope
import database.LabworkApplicationDb
import database.LabworkApplicationTable
import models.LabworkApplicationProtocol
import models.RawJson
import play.api.libs.json.Json
import play.api.mvc.AbstractController
import play.api.mvc.AnyContent
import play.api.mvc.ControllerComponents
import play.api.mvc.Request
import play.api.mvc.Result
import security.LWMRole._
import security.SecurityActionChain
import service.sheet.ApplicantExport
import service.sheet.FileStreamResult
import slick.jdbc.PostgresProfile.api._
import utils.Ops.ensure
import utils.Ops.OptionOps

@Singleton
final class LabworkApplicationController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    applicationDao: LabworkApplicationDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with Secured
    with SecureControllerContext
    with ResultOps
    with RequestOps
    with JsonParser
    with FileStreamResult {

  // Students manage their own application only

  def create() =
    contextFrom(Create).asyncAction { request =>
      asApplicant(request, UUID.randomUUID)(applicationDao.submit(_, course = None).rawCreated)
    }

  def update(id: UUID) =
    contextFrom(Update).asyncAction { request =>
      asApplicant(request, id)(applicationDao.revise(_, course = None).rawResult)
    }

  def invalidate(id: UUID) =
    contextFrom(Delete).asyncAction { request =>
      userId(request).flatMap(student => withdraw(id, userFilter(student), None)).rawResult
    }

  /** `revise` makes sure that the applicant of the request is the one of the stored application. */
  private def asApplicant(request: Request[AnyContent], id: UUID)(
      f: LabworkApplicationDb => Future[Result]
  ): Future[Result] =
    (for {
      student <- userId(request)
      entry   <- application(request, id)
    } yield student -> entry).flatMap {
      case (student, entry) if entry.applicant == student => f(entry)
      case _                                              =>
        Future.successful(
          Unauthorized(
            Json.obj(
              "status"  -> "KO",
              "message" -> s"${request.systemId.getOrElse("")} is unauthorized for the current action"
            )
          )
        )
    }

  private def userId(request: Request[AnyContent]): Future[UUID] = request.currentUser.toFuture.map(_.id)

  // Course members

  def allFrom(course: String, labwork: UUID) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      applicationDao.ofLabwork(UUID.fromString(course), labwork).rawResult
    }

  def countFrom(course: String, labwork: UUID) =
    restrictedContext(course)(GetAll).asyncAction { _ =>
      applicationDao.count(List(labworkFilter(labwork), courseFilter(UUID.fromString(course)))).jsonResult
    }

  def createFrom(course: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      application(request, UUID.randomUUID)
        .flatMap(applicationDao.submit(_, Some(UUID.fromString(course))))
        .rawCreated
    }

  def updateFrom(course: String, id: UUID) =
    restrictedContext(course)(Update).asyncAction { request =>
      application(request, id).flatMap(applicationDao.revise(_, Some(UUID.fromString(course)))).rawResult
    }

  def invalidateFrom(course: String, id: UUID) =
    restrictedContext(course)(Delete).asyncAction { _ =>
      val courseId = UUID.fromString(course)
      withdraw(id, courseFilter(courseId), Some(courseId)).rawResult
    }

  def renderApplicantSheet(course: String, labwork: UUID) =
    restrictedContext(course)(Get).asyncAction { _ =>
      applicationDao
        .transaction(for {
          header     <- LabworkScope.header(UUID.fromString(course), labwork)
          applicants <- applicationDao.applicants(labwork)
          _          <- ensure(applicants.nonEmpty, "no applications found")
        } yield ApplicantExport.createSheet(applicants, header))
        .jsonResult(toResult)
    }

  private def application(request: Request[AnyContent], id: UUID): Future[LabworkApplicationDb] =
    Future
      .fromTry(parseJson[LabworkApplicationProtocol](request))
      .map(p => LabworkApplicationDb(p.labwork, p.applicant, p.friends, id = id))

  private def withdraw(
      id: UUID,
      allowed: LabworkApplicationTable => Rep[Boolean],
      course: Option[UUID]
  ): Future[RawJson] = {
    val application = applicationDao.filterBy(List(idFilter(id), allowed))
    applicationDao.transaction(for {
      labwork <- application.map(_.labwork).result.headOption
      _       <- labwork.fold[DBIO[Unit]](DBIO.failed(NoEntityFound))(LabworkScope.lock(_, course))
      _       <- applicationDao.invalidateSingleQuery(application)
    } yield RawJson(Json.stringify(Json.obj("id" -> id))))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Create | Update | Delete => PartialSecureBlock(List(StudentRole))
  }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case GetAll                         => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
    case Get | Create | Update | Delete => SecureBlock(restrictionId, List(CourseManager))
  }
}
