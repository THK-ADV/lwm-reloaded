package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.util.Failure
import scala.util.Try

import dao.AuthorityDao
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

object RoomController {
  lazy val labelAttribute = "label"
}

@Singleton
final class RoomController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: RoomDao,
    val securedAction: SecurityActionChain
) extends AbstractCRUDController[RoomProtocol, RoomTable, RoomDb, Room](cc) {

  import RoomController._

  protected implicit override val writes: Writes[Room] = Room.writes

  protected implicit override val reads: Reads[RoomProtocol] = RoomProtocol.reads

  protected override def makeTableFilter(attribute: String, value: String): Try[TableFilterPredicate] =
    (attribute, value) match {
      case (`labelAttribute`, l) => l.makeLabelEqualsFilter
      case _                     => Failure(new Throwable(s"Unknown attribute $attribute"))
    }

  protected override def toDbModel(protocol: RoomProtocol, existingId: Option[UUID]): RoomDb = {
    import utils.date.DateTimeOps.LocalDateTimeConverter
    RoomDb(
      protocol.label,
      protocol.description,
      protocol.capacity,
      LocalDateTime.now.timestamp,
      None,
      existingId.getOrElse(UUID.randomUUID)
    )
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get    => PartialSecureBlock(List(StudentRole, EmployeeRole))
    case GetAll => PartialSecureBlock(List(EmployeeRole))
    case _      => PartialSecureBlock(List(Admin))
  }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] =
    forbiddenAction()
}
