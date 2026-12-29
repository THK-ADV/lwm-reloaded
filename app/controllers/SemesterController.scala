package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import dao._
import database.SemesterDb
import database.SemesterTable
import models.Semester
import models.SemesterProtocol
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole.Admin
import security.LWMRole.EmployeeRole
import security.LWMRole.StudentRole
import security.SecurityActionChain

@Singleton
final class SemesterController @Inject() (
    cc: ControllerComponents,
    val abstractDao: SemesterDao,
    val securedAction: SecurityActionChain
) extends AbstractCRUDController[SemesterProtocol, SemesterTable, SemesterDb, Semester](cc) {

  import utils.date.DateTimeOps.LocalDateConverter
  import utils.date.DateTimeOps.LocalDateTimeConverter

  protected implicit override val writes: Writes[Semester] = Semester.writes

  protected implicit override val reads: Reads[SemesterProtocol] = SemesterProtocol.reads

  protected override def toDbModel(protocol: SemesterProtocol, existingId: Option[UUID]): SemesterDb =
    SemesterDb(
      protocol.label,
      protocol.abbreviation,
      protocol.start.sqlDate,
      protocol.end.sqlDate,
      protocol.examStart.sqlDate,
      LocalDateTime.now.timestamp,
      existingId.getOrElse(UUID.randomUUID)
    )

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get | GetAll => PartialSecureBlock(List(StudentRole, EmployeeRole))
    case _            => PartialSecureBlock(List(Admin))
  }
}
