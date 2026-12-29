package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext

import controllers.helper._
import dao.DegreeDao
import database.DegreeDb
import models.DegreeProtocol
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import security.LWMRole.Admin
import security.LWMRole.EmployeeRole
import security.LWMRole.StudentRole
import security.SecurityActionChain
import utils.date.DateTimeOps.LocalDateTimeConverter

@Singleton
final class DegreeController @Inject() (
    cc: ControllerComponents,
    degreeDao: DegreeDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with JsonParser {

  def all() = contextFrom(GetAll).asyncAction(_ => degreeDao.get().jsonResult)

  def get(id: UUID) = contextFrom(Get).asyncAction(_ => degreeDao.getSingle(id).jsonResult(id.toString))

  def update(id: UUID) =
    contextFrom(Update).asyncAction { request =>
      parseJson[DegreeProtocol](request)
        .flatMap(p => degreeDao.update(DegreeDb(p.label, p.abbreviation, LocalDateTime.now.timestamp, id)))
        .map(_.toUniqueEntity)
        .jsonResult
    }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get    => PartialSecureBlock(List(EmployeeRole, StudentRole))
    case GetAll => PartialSecureBlock(List(EmployeeRole))
    case Update => PartialSecureBlock(List(Admin))
  }
}
