package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.util.Failure
import scala.util.Try

import dao._
import database.DegreeDb
import database.DegreeTable
import security.LWMRole.Admin
import security.LWMRole.EmployeeRole
import security.LWMRole.God
import security.LWMRole.StudentRole
import models.Degree
import models.DegreeProtocol
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.SecurityActionChain

object DegreeController {
  lazy val labelAttribute        = "label"
  lazy val abbreviationAttribute = "abbreviation"
}

@Singleton
final class DegreeController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: DegreeDao,
    val securedAction: SecurityActionChain
) extends AbstractCRUDController[DegreeProtocol, DegreeTable, DegreeDb, Degree](cc) {

  import utils.date.DateTimeOps.LocalDateTimeConverter
  import DegreeController._

  protected implicit override val writes: Writes[Degree] = Degree.writes

  protected implicit override val reads: Reads[DegreeProtocol] = DegreeProtocol.reads

  protected override def makeTableFilter(attribute: String, value: String): Try[TableFilterPredicate] =
    (attribute, value) match {
      case (`labelAttribute`, l)        => l.makeLabelEqualsFilter
      case (`abbreviationAttribute`, a) => a.makeAbbrevFilter
      case _                            => Failure(new Throwable(s"Unknown attribute $attribute"))
    }

  protected override def toDbModel(protocol: DegreeProtocol, existingId: Option[UUID]): DegreeDb =
    DegreeDb(
      protocol.label,
      protocol.abbreviation,
      LocalDateTime.now.timestamp,
      None,
      existingId.getOrElse(UUID.randomUUID)
    )

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] =
    forbiddenAction()

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get    => PartialSecureBlock(List(EmployeeRole, StudentRole))
    case GetAll => PartialSecureBlock(List(EmployeeRole))
    case Update => PartialSecureBlock(List(Admin))
    case _      => PartialSecureBlock(List(God))
  }
}
