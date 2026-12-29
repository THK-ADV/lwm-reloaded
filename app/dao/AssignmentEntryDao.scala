package dao

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql
import dao.helper.NoEntityFound
import database._
import models._
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter
import utils.Ops.ensure

object AssignmentEntryDao {
  private val json =
    """json_build_object('id', a."ID", 'index', a."INDEX", 'label', a."LABEL", 'duration', a."DURATION", 'types', (
      |  select coalesce(json_agg(json_build_object('entryType', t."ENTRY_TYPE")), '[]')
      |  from "ASSIGNMENT_ENTRY_TYPE" t where t."ASSIGNMENT_ENTRY" = a."ID"
      |))""".stripMargin
}

trait AssignmentEntryDao extends TableDao[AssignmentEntryTable, AssignmentEntryDb] {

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
      where a."LABWORK" = $labwork and l."COURSE" = $course
    """.as[RawJson].head)
  }

  private def lockPlan(course: UUID, labwork: UUID): DBIO[Unit] =
    LabworkScope.lock(course, labwork) >> {
      val scheduled = TableQuery[ScheduleEntryTable].filter(_.labwork === labwork).exists
      val cards     = TableQuery[ReportCardEntryTable].filter(_.labwork === labwork).exists
      Query(scheduled || cards).result.head.flatMap(locked =>
        ensure(!locked, "Der Aufgabenplan ist durch den Staffelplan oder Notenhefte gesperrt.")
      )
    }

  def createIn(course: UUID, p: AssignmentEntryProtocol): Future[RawJson] = {
    val id = UUID.randomUUID

    transaction(for {
      _    <- lockPlan(course, p.labwork)
      last <- rows.filter(_.labwork === p.labwork).map(_.index).max.result
      _    <- tableQuery += AssignmentEntryDb(p.labwork, last.fold(0)(_ + 1), p.label, p.duration, id = id)
      _    <- addTypes(id, p)
      json <- entry(id)
    } yield json)
  }

  /** The labwork and the position of an assignment never change. */
  def updateIn(course: UUID, id: UUID, p: AssignmentEntryProtocol): Future[RawJson] =
    transaction(for {
      _     <- lockPlan(course, p.labwork)
      found <- rows
        .filter(e => e.id === id && e.labwork === p.labwork)
        .map(e => (e.label, e.duration, e.lastModified))
        .update((p.label, p.duration, LocalDateTime.now.timestamp))
      _    <- if (found == 0) DBIO.failed(NoEntityFound) else DBIO.unit
      _    <- assignmentEntryTypeQuery.filter(_.assignmentEntry === id).delete
      _    <- addTypes(id, p)
      json <- entry(id)
    } yield json)

  /** Removes an assignment, closes the gap and answers the remaining plan. */
  def removeFrom(course: UUID, id: UUID): Future[RawJson] = {
    import database.LwmPostgresProfile.api.actionBasedSQLInterpolation
    import JsonSql.setUuid

    transaction(for {
      labwork <- rows.filter(e => e.id === id && e.memberOfCourse(course)).map(_.labwork).result.headOption
      _       <- labwork.fold[DBIO[Unit]](DBIO.failed(NoEntityFound))(lockPlan(course, _))
      removed <- rows.filter(_.id === id).delete
      _       <- if (removed == 0) DBIO.failed(NoEntityFound) else DBIO.unit
      _       <- sqlu"""
        update "ASSIGNMENT_ENTRY" a set "INDEX" = o.index
        from (
          select "ID", row_number() over (order by "INDEX") - 1 as index from "ASSIGNMENT_ENTRY"
          where "LABWORK" = ${labwork.get}
        ) o
        where a."ID" = o."ID" and a."INDEX" <> o.index
      """
    } yield labwork.get).flatMap(ofLabwork(course, _))
  }

  /** Copies the assignments of another labwork of the course into a labwork that has none. */
  def takeover(course: UUID, source: UUID, target: UUID): Future[RawJson] = {
    import database.LwmPostgresProfile.api.actionBasedSQLInterpolation
    import JsonSql.setUuid

    transaction(for {
      _      <- lockPlan(course, target)
      _      <- LabworkScope.check(course, source)
      exists <- rows.filter(_.labwork === target).exists.result
      _      <- ensure(!exists, "labwork already has assignment entries")
      copied <- sqlu"""
        with source as materialized (
          select gen_random_uuid() as id, a.* from "ASSIGNMENT_ENTRY" a
          where a."LABWORK" = $source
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
    db.run(rows.filter(_.labwork === labwork).sortBy(_.index).map(_.duration).result).map(_.toVector)

  private def entry(id: UUID): DBIO[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    sql"""select #${AssignmentEntryDao.json} from "ASSIGNMENT_ENTRY" a where a."ID" = $id""".as[RawJson].head
  }

  private def addTypes(id: UUID, p: AssignmentEntryProtocol) =
    assignmentEntryTypeQuery ++= p.types.map(t => AssignmentEntryTypeDb(id, t.entryType))
}

final class AssignmentEntryDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext)
    extends AssignmentEntryDao
