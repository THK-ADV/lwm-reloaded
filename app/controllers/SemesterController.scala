package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper._
import dao.SemesterDao
import database.SemesterDb
import models.SemesterProtocol
import play.api.mvc.AbstractController
import play.api.mvc.AnyContent
import play.api.mvc.ControllerComponents
import play.api.mvc.Request
import security.LWMRole.Admin
import security.LWMRole.EmployeeRole
import security.LWMRole.StudentRole
import security.SecurityActionChain
import utils.date.DateTimeOps.LocalDateConverter
import utils.date.DateTimeOps.LocalDateTimeConverter

@Singleton
final class SemesterController @Inject() (
    cc: ControllerComponents,
    semesterDao: SemesterDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with JsonParser {

  def all() = contextFrom(GetAll).asyncAction(_ => semesterDao.get().jsonResult)

  def get(id: UUID) = contextFrom(Get).asyncAction(_ => semesterDao.getSingle(id).jsonResult(id.toString))

  def create() =
    contextFrom(Create).asyncAction(
      semester(_, UUID.randomUUID).flatMap(semesterDao.create).map(_.toUniqueEntity).created
    )

  def update(id: UUID) =
    contextFrom(Update).asyncAction(semester(_, id).flatMap(semesterDao.update).map(_.toUniqueEntity).jsonResult)

  private def semester(request: Request[AnyContent], id: UUID): Future[SemesterDb] =
    parseJson[SemesterProtocol](request).map { p =>
      SemesterDb(
        p.label,
        p.abbreviation,
        p.start.sqlDate,
        p.end.sqlDate,
        p.examStart.sqlDate,
        LocalDateTime.now.timestamp,
        id
      )
    }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get | GetAll => PartialSecureBlock(List(StudentRole, EmployeeRole))
    case _            => PartialSecureBlock(List(Admin))
  }
}
