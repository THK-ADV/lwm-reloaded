package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper._
import dao.AuthorityDao
import dao.CourseDao
import database.CourseDb
import models.CourseLike
import models.CourseProtocol
import play.api.mvc.AbstractController
import play.api.mvc.AnyContent
import play.api.mvc.ControllerComponents
import play.api.mvc.Request
import security.LWMRole._
import security.SecurityActionChain
import slick.dbio.DBIO
import utils.date.DateTimeOps.LocalDateTimeConverter
import utils.Ops.ensure
import utils.Ops.OptionOps

@Singleton
final class CourseController @Inject() (
    cc: ControllerComponents,
    courseDao: CourseDao,
    authorityDao: AuthorityDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with JsonParser {

  def all() = contextFrom(GetAll).asyncAction(_ => courseDao.get().jsonResult)

  def get(id: UUID) = contextFrom(Get).asyncAction(_ => courseDao.getSingle(id).jsonResult(id.toString))

  def create() =
    contextFrom(Create).asyncAction { request =>
      save(request, UUID.randomUUID)(course =>
        courseDao.createQuery(course) >> authorityDao
          .createCourseManager(course.id, course.lecturer)
          .flatMap(created => ensure(created == 1, s"Missing role ${CourseManager.label}"))
      ).created
    }

  /** A new lecturer takes over the course manager grant of the previous one. */
  def updateFrom(id: UUID) =
    restrictedContext(id)(Update).asyncAction { request =>
      save(request, id)(course =>
        for {
          previous <- courseDao.replace(course)
          _        <-
            if (previous == course.lecturer) DBIO.unit
            else authorityDao.transferCourseManagerQuery(course.id, previous, course.lecturer)
        } yield ()
      ).jsonResult
    }

  private def save(request: Request[AnyContent], id: UUID)(action: CourseDb => DBIO[Any]): Future[CourseLike] =
    for {
      p <- parseJson[CourseProtocol](request)
      now = LocalDateTime.now.timestamp
      _ <- courseDao.transaction(
        action(CourseDb(p.label, p.description, p.abbreviation, p.lecturer, p.semesterIndex, now, id))
      )
      saved  <- courseDao.getSingle(id)
      course <- saved.toFuture
    } yield course

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get    => PartialSecureBlock(List(EmployeeRole, StudentRole))
    case GetAll => PartialSecureBlock(List(EmployeeRole))
    case Create => PartialSecureBlock(List(Admin))
  }

  protected override def restrictedContext(restrictionId: UUID): PartialFunction[Rule, SecureContext] = {
    case Update => SecureBlock(restrictionId, List(CourseManager))
  }
}
