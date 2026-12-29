package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import dao.RoomDao
import database.RoomDb
import database.RoomTable
import models.Room
import models.RoomProtocol
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole.Admin
import security.LWMRole.EmployeeRole
import security.LWMRole.StudentRole
import security.SecurityActionChain

@Singleton
final class RoomController @Inject() (
    cc: ControllerComponents,
    val abstractDao: RoomDao,
    val securedAction: SecurityActionChain
) extends AbstractCRUDController[RoomProtocol, RoomTable, RoomDb, Room](cc) {

  protected implicit override val writes: Writes[Room] = Room.writes

  protected implicit override val reads: Reads[RoomProtocol] = RoomProtocol.reads

  protected override def toDbModel(protocol: RoomProtocol, existingId: Option[UUID]): RoomDb = {
    import utils.date.DateTimeOps.LocalDateTimeConverter
    RoomDb(
      protocol.label,
      protocol.description,
      protocol.capacity,
      LocalDateTime.now.timestamp,
      existingId.getOrElse(UUID.randomUUID)
    )
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get    => PartialSecureBlock(List(StudentRole, EmployeeRole))
    case GetAll => PartialSecureBlock(List(EmployeeRole))
    case _      => PartialSecureBlock(List(Admin))
  }
}
