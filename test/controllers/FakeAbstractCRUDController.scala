package controllers

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext

import dao.AbstractDao
import dao.AuthorityDao
import database.UniqueTable
import models.UniqueDbEntity
import models.UniqueEntity
import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.SecurityActionChain
import slick.jdbc.PostgresProfile
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

case class FakeProtocol(string: String, int: Int)

case class FakeModel(string: String, int: Int, id: UUID) extends UniqueEntity

class FakeTable(tag: Tag) extends Table[FakeDb](tag, "FAKE") with UniqueTable {
  def string = column[String]("STRING")

  def int = column[Int]("INT")

  override def * = (string, int, lastModified, invalidated, id).mapTo[FakeDb]
}

case class FakeDb(
    string: String,
    int: Int,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    invalidated: Option[Timestamp] = None,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity {
  override def toUniqueEntity: FakeModel = FakeModel(string, int, id)
}

class FakeAbstractDao @Inject() (val db: Database, implicit val executionContext: ExecutionContext)
    extends AbstractDao[FakeTable, FakeDb, FakeModel] {
  protected override val tableQuery = TableQuery[FakeTable]

  protected override def toAtomic(query: PostgresProfile.api.Query[FakeTable, FakeDb, Seq]) = toUniqueEntity(query)

  protected override def toUniqueEntity(query: PostgresProfile.api.Query[FakeTable, FakeDb, Seq]) = {
    db.run(query.result.map(_.map(_.toUniqueEntity)))
  }

  protected override def existsQuery(entity: FakeDb): PostgresProfile.api.Query[FakeTable, FakeDb, Seq] = {
    filterValidOnly(_.string === entity.string)
  }

  protected override def shouldUpdate(existing: FakeDb, toUpdate: FakeDb): Boolean = {
    existing.int != toUpdate.int && existing.string == toUpdate.string
  }
}

class FakeAbstractCRUDController @Inject() (
    val cc: ControllerComponents,
    val abstractDao: FakeAbstractDao,
    val authorityDao: AuthorityDao,
    val securedAction: SecurityActionChain
) extends AbstractCRUDController[FakeProtocol, FakeTable, FakeDb, FakeModel](cc) {
  protected implicit override def writes: Writes[FakeModel] = Json.writes[FakeModel]

  protected implicit override def reads: Reads[FakeProtocol] = Json.reads[FakeProtocol]

  protected override def toDbModel(protocol: FakeProtocol, existingId: Option[UUID]): FakeDb = {
    FakeDb(protocol.string, protocol.int, id = existingId.getOrElse(UUID.randomUUID))
  }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case _ => NonSecureBlock
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case _ => NonSecureBlock
  }
}
