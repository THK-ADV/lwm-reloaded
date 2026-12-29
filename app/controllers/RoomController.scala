package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper._
import dao.RoomDao
import database.RoomDb
import models.RoomProtocol
import play.api.mvc.AbstractController
import play.api.mvc.AnyContent
import play.api.mvc.ControllerComponents
import play.api.mvc.Request
import security.LWMRole.Admin
import security.LWMRole.EmployeeRole
import security.LWMRole.StudentRole
import security.SecurityActionChain
import utils.date.DateTimeOps.LocalDateTimeConverter

@Singleton
final class RoomController @Inject() (
    cc: ControllerComponents,
    roomDao: RoomDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with JsonParser {

  def all() = contextFrom(GetAll).asyncAction(_ => roomDao.get().jsonResult)

  def get(id: UUID) = contextFrom(Get).asyncAction(_ => roomDao.getSingle(id).jsonResult(id.toString))

  def create() =
    contextFrom(Create).asyncAction(room(_, UUID.randomUUID).flatMap(roomDao.create).map(_.toUniqueEntity).created)

  def update(id: UUID) =
    contextFrom(Update).asyncAction(room(_, id).flatMap(roomDao.update).map(_.toUniqueEntity).jsonResult)

  private def room(request: Request[AnyContent], id: UUID): Future[RoomDb] =
    parseJson[RoomProtocol](request)
      .map(p => RoomDb(p.label, p.description, p.capacity, LocalDateTime.now.timestamp, id))

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get    => PartialSecureBlock(List(StudentRole, EmployeeRole))
    case GetAll => PartialSecureBlock(List(EmployeeRole))
    case _      => PartialSecureBlock(List(Admin))
  }
}
