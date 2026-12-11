package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.util.Failure
import scala.util.Success
import scala.util.Try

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

object SemesterController {
  lazy val startAttribute        = "start"
  lazy val endAttribute          = "end"
  lazy val sinceAttribute        = "since"
  lazy val untilAttribute        = "until"
  lazy val labelAttribute        = "label"
  lazy val abbreviationAttribute = "abbreviation"
  lazy val selectAttribute       = "select"
  lazy val currentValue          = "current"
}

@Singleton
final class SemesterController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: SemesterDao,
    val securedAction: SecurityActionChain
) extends AbstractCRUDController[SemesterProtocol, SemesterTable, SemesterDb, Semester](cc) {

  import SemesterController._
  import dao.SemesterDao._
  import utils.date.DateTimeOps.LocalDateConverter
  import utils.date.DateTimeOps.LocalDateTimeConverter
  import utils.date.DateTimeOps.StringConverter

  protected implicit override val writes: Writes[Semester] = Semester.writes

  protected implicit override val reads: Reads[SemesterProtocol] = SemesterProtocol.reads

  protected override def makeTableFilter(attribute: String, value: String): Try[TableFilterPredicate] =
    (attribute, value) match {
      case (`startAttribute`, s)               => s.localDate.map(startFilter)
      case (`endAttribute`, e)                 => e.localDate.map(endFilter)
      case (`sinceAttribute`, s)               => s.localDate.map(sinceFilter)
      case (`untilAttribute`, u)               => u.localDate.map(untilFilter)
      case (`labelAttribute`, l)               => l.makeLabelEqualsFilter
      case (`abbreviationAttribute`, a)        => a.makeAbbrevFilter
      case (`selectAttribute`, `currentValue`) => Success(currentFilter())
      case (`selectAttribute`, other)          =>
        Failure(new Throwable(s"Value of $selectAttribute must be $currentValue, but was $other"))
      case _ => Failure(new Throwable(s"Unknown attribute $attribute"))
    }

  protected override def toDbModel(protocol: SemesterProtocol, existingId: Option[UUID]): SemesterDb =
    SemesterDb(
      protocol.label,
      protocol.abbreviation,
      protocol.start.sqlDate,
      protocol.end.sqlDate,
      protocol.examStart.sqlDate,
      LocalDateTime.now.timestamp,
      None,
      existingId.getOrElse(UUID.randomUUID)
    )

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get | GetAll => PartialSecureBlock(List(StudentRole, EmployeeRole))
    case _            => PartialSecureBlock(List(Admin))
  }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] =
    forbiddenAction()
}
