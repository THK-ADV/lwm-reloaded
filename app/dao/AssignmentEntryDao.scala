package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.DatabaseExpander
import dao.helper.JsonSql
import dao.helper.NoEntityFound
import database._
import models._
import slick.dbio.Effect
import slick.jdbc.PostgresProfile
import slick.jdbc.PostgresProfile.api._
import slick.lifted.TableQuery
import utils.Ops.ensure

object AssignmentEntryDao {
  private val json =
    """json_build_object('id', a."ID", 'index', a."INDEX", 'label', a."LABEL", 'duration', a."DURATION", 'types', (
      |  select coalesce(json_agg(json_build_object('entryType', t."ENTRY_TYPE")), '[]')
      |  from "ASSIGNMENT_ENTRY_TYPE" t where t."ASSIGNMENT_ENTRY" = a."ID"
      |))""".stripMargin
}

trait AssignmentEntryDao extends AbstractDao[AssignmentEntryTable, AssignmentEntryDb, AssignmentEntry] {

  override val tableQuery = TableQuery[AssignmentEntryTable]

  val assignmentEntryTypeQuery: TableQuery[AssignmentEntryTypeTable] = TableQuery[AssignmentEntryTypeTable]

  /** The assignments of a labwork in their order, without the labwork itself. */
  def ofLabwork(course: UUID, labwork: UUID): Future[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    db.run(sql"""
      select coalesce(json_agg(#${AssignmentEntryDao.json} order by a."INDEX"), '[]')
      from "ASSIGNMENT_ENTRY" a
      join "LABWORK" l on l."ID" = a."LABWORK"
      where a."LABWORK" = $labwork and l."COURSE" = $course and a."INVALIDATED" is null
    """.as[RawJson].head)
  }

  def createIn(course: UUID, p: AssignmentEntryProtocol): Future[RawJson] = {
    val id = UUID.randomUUID

    transaction(for {
      _     <- LabworkScope.lock(course, p.labwork)
      index <- filterValidOnly(_.labwork === p.labwork).length.result
      _     <- createQuery(dbModel(p, index, id))
      json  <- entry(id)
    } yield json)
  }

  /** The labwork and the position of an assignment never change. */
  def updateIn(course: UUID, id: UUID, p: AssignmentEntryProtocol): Future[RawJson] =
    transaction(for {
      _     <- LabworkScope.lock(course, p.labwork)
      index <- filterValidOnly(e => e.id === id && e.labwork === p.labwork).map(_.index).result.headOption
      _     <- index.fold[DBIO[Any]](DBIO.failed(NoEntityFound))(i => updateQuery(dbModel(p, i, id)))
      json  <- entry(id)
    } yield json)

  /** Removes an assignment and closes the gap. */
  def removeFrom(course: UUID, id: UUID): Future[Unit] = {
    import database.LwmPostgresProfile.api.actionBasedSQLInterpolation
    import JsonSql.setUuid

    transaction(for {
      labwork <- filterValidOnly(e => e.id === id && e.memberOfCourse(course)).map(_.labwork).result.headOption
      _       <- labwork.fold[DBIO[Unit]](DBIO.failed(NoEntityFound))(LabworkScope.lock(course, _))
      _       <- invalidateSingle(id)
      _       <- sqlu"""
        update "ASSIGNMENT_ENTRY" a set "INDEX" = o.index
        from (
          select "ID", row_number() over (order by "INDEX") - 1 as index from "ASSIGNMENT_ENTRY"
          where "LABWORK" = ${labwork.get} and "INVALIDATED" is null
        ) o
        where a."ID" = o."ID" and a."INDEX" <> o.index
      """
    } yield ())
  }

  /** Copies the assignments of another labwork of the course into a labwork that has none. */
  def takeover(course: UUID, source: UUID, target: UUID): Future[RawJson] = {
    import database.LwmPostgresProfile.api.actionBasedSQLInterpolation
    import JsonSql.setUuid

    transaction(for {
      _      <- LabworkScope.lock(course, target)
      _      <- LabworkScope.check(course, source)
      exists <- filterValidOnly(_.labwork === target).exists.result
      _      <- ensure(!exists, "labwork already has assignment entries")
      copied <- sqlu"""
        with source as materialized (
          select gen_random_uuid() as id, a.* from "ASSIGNMENT_ENTRY" a
          where a."LABWORK" = $source and a."INVALIDATED" is null
        ), types as (
          insert into "ASSIGNMENT_ENTRY_TYPE" ("ID", "ASSIGNMENT_ENTRY", "ENTRY_TYPE")
          select gen_random_uuid(), s.id, t."ENTRY_TYPE" from source s
          join "ASSIGNMENT_ENTRY_TYPE" t on t."ASSIGNMENT_ENTRY" = s."ID"
        )
        insert into "ASSIGNMENT_ENTRY" ("ID", "LABWORK", "INDEX", "LABEL", "DURATION", "LAST_MODIFIED")
        select id, $target, "INDEX", "LABEL", "DURATION", localtimestamp(3) from source
      """
      _ <- ensure(copied > 0, "source labwork has no assignment entries")
    } yield ()).flatMap(_ => ofLabwork(course, target))
  }

  /** The weeks each assignment takes, in order. */
  def durations(labwork: UUID): Future[Vector[Int]] =
    db.run(filterValidOnly(_.labwork === labwork).sortBy(_.index).map(_.duration).result).map(_.toVector)

  private def entry(id: UUID): DBIO[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    sql"""select #${AssignmentEntryDao.json} from "ASSIGNMENT_ENTRY" a where a."ID" = $id""".as[RawJson].head
  }

  private def dbModel(p: AssignmentEntryProtocol, index: Int, id: UUID): AssignmentEntryDb =
    AssignmentEntryDb(
      p.labwork,
      index,
      p.label,
      p.types.map(t => AssignmentEntryTypeDb(id, t.entryType)),
      p.duration,
      id = id
    )

  protected override def toAtomic(
      query: Query[AssignmentEntryTable, AssignmentEntryDb, Seq]
  ): Future[Seq[AssignmentEntry]] = toUniqueEntity(query)

  protected override def toUniqueEntity(
      query: Query[AssignmentEntryTable, AssignmentEntryDb, Seq]
  ): Future[Seq[AssignmentEntry]] =
    db.run(
      query
        .joinLeft(assignmentEntryTypeQuery)
        .on(_.id === _.assignmentEntry)
        .result
        .map(
          _.groupMap(_._1)(_._2)
            .map {
              case (entry, types) => entry.copy(types = types.flatten.toSet).toUniqueEntity
            }
            .toSeq
        )
    )

  protected override def existsQuery(entity: AssignmentEntryDb): Query[AssignmentEntryTable, AssignmentEntryDb, Seq] = {
    filterValidOnly(e => e.labwork === entity.labwork && e.index === entity.index)
  }

  protected override def shouldUpdate(existing: AssignmentEntryDb, toUpdate: AssignmentEntryDb): Boolean = {
    existing.labwork == toUpdate.labwork && existing.index == toUpdate.index
  }

  protected override val databaseExpander: Option[DatabaseExpander[AssignmentEntryDb]] = Some(
    new DatabaseExpander[AssignmentEntryDb] {

      override def expandCreationOf[X <: Effect](
          entities: AssignmentEntryDb*
      ): DBIOAction[Seq[AssignmentEntryDb], NoStream, Effect.Write & Any] = {
        for {
          _ <- assignmentEntryTypeQuery ++= entities.flatMap(_.types)
        } yield entities
      }

      override def expandDeleteOf(entity: AssignmentEntryDb) = {
        for {
          _ <- assignmentEntryTypeQuery.filter(_.assignmentEntry === entity.id).delete
        } yield entity
      }

      override def expandUpdateOf(entity: AssignmentEntryDb) = {
        for {
          d <- expandDeleteOf(entity)
          c <- expandCreationOf(d)
        } yield c.head
      }
    }
  )

  protected override val schemas: List[PostgresProfile.DDL] = List(
    tableQuery.schema,
    assignmentEntryTypeQuery.schema
  )
}

final class AssignmentEntryDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext)
    extends AssignmentEntryDao
