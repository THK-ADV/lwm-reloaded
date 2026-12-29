package dao

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql
import database._
import models._
import models.genesis.RivalEntry
import models.genesis.SchedulePlan
import slick.jdbc.GetResult
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._
import utils.Ops.ensure

trait ScheduleEntryDao extends TableDao[ScheduleEntryTable, ScheduleEntryDb] {

  override val tableQuery = TableQuery[ScheduleEntryTable]

  val scheduleEntrySupervisorQuery: TableQuery[ScheduleEntrySupervisorTable] = TableQuery[ScheduleEntrySupervisorTable]
  protected val groupQuery: TableQuery[GroupTable]                           = TableQuery[GroupTable]
  protected val groupMembershipQuery: TableQuery[GroupMembershipTable]       = TableQuery[GroupMembershipTable]

  /** The schedule of a labwork, without the labwork itself. `size` is the number of group members. */
  def ofLabwork(course: UUID, labwork: UUID): Future[RawJson] = db.run(scheduleOf(course, labwork))

  private def scheduleOf(course: UUID, labwork: UUID): DBIO[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    sql"""
      select coalesce(json_agg(json_build_object(
        'id', s."ID",
        #${slot("s")},
        'room', #${roomLabel("r")},
        'supervisor', (
          select coalesce(json_agg(#${person("u")}), '[]') from "SCHEDULE_ENTRY_SUPERVISOR" v
          join "USERS" u on u."ID" = v."SUPERVISOR"
          where v."SCHEDULE_ENTRY" = s."ID"
        ),
        'group', json_build_object('id', g."ID", 'label', g."LABEL", 'size', g.size)
      ) order by s."DATE", s."START", g."LABEL"), '[]')
      from "SCHEDULE_ENTRY" s
      join "LABWORK" l on l."ID" = s."LABWORK"
      join "ROOMS" r on r."ID" = s."ROOM"
      -- counting once per group instead of once per appointment
      join (
        select g."ID", g."LABEL", count(m."ID") as size from "GROUP" g
        left join "GROUP_MEMBERSHIP" m on m."GROUP" = g."ID"
        where g."LABWORK" = $labwork
        group by g."ID"
      ) g on g."ID" = s."GROUP"
      where s."LABWORK" = $labwork and l."COURSE" = $course
    """.as[RawJson].head
  }

  /** Creates the groups and appointments of a labwork that has none yet. */
  def createSchedule(course: UUID, plan: SchedulePlan): Future[RawJson] = {
    val groups    = plan.groups.map(g => GroupDb(g.label, plan.labwork, g.members, id = g.id))
    val ids       = groups.iterator.map(_.id).toSet
    val scheduled = plan.entries.iterator.map(_.group).toSet
    val entries   = plan.entries.map { e =>
      ScheduleEntryDb(plan.labwork, e.start.sqlTime, e.end.sqlTime, e.date.sqlDate, e.room, e.supervisor, e.group)
    }

    transaction(
      for {
        _       <- LabworkScope.lock(course, plan.labwork)
        planned <- groupQuery.filter(_.labwork === plan.labwork).exists.result
        _       <- ensure(!planned, "labwork already has groups")
        _       <- ensure(entries.nonEmpty, "a schedule needs at least one appointment")
        _       <- ensure(ids.size == groups.size, "group ids must be unique")
        _       <- ensure(ids == scheduled, "groups and appointments do not match")
        _       <- groupQuery ++= groups
        _       <- groupMembershipQuery ++= groups.flatMap(g => g.members.map(GroupMembership(g.id, _)))
        _       <- tableQuery ++= entries
        _       <- scheduleEntrySupervisorQuery ++= entries
          .flatMap(e => e.supervisor.map(ScheduleEntrySupervisor(e.id, _)))
        schedule <- scheduleOf(course, plan.labwork)
      } yield schedule
    )
  }

  /** Reset the plan atomically. The caller must have confirmed the loss of any report cards. */
  def deleteSchedule(course: UUID, labwork: UUID, includeReportCards: Boolean): Future[Int] =
    transaction(for {
      _ <- LabworkScope.lock(course, labwork)
      _ <- LabworkScope.ensureUnevaluated(labwork, None)
      cards = TableQuery[ReportCardEntryTable].filter(_.labwork === labwork)
      _ <-
        if (includeReportCards) cards.delete
        else cards.exists.result.flatMap(exists => ensure(!exists, "Bitte das Löschen der Notenhefte bestätigen."))
      deleted <- tableQuery.filter(_.labwork === labwork).delete
      _       <- groupQuery.filter(_.labwork === labwork).delete
      _       <- TableQuery[LabworkTable]
        .filter(l => l.id === labwork && l.published)
        .map(l => (l.published, l.lastModified))
        .update((false, LocalDateTime.now.timestamp))
    } yield deleted)

  /**
   * Appointments that applicants of the labwork attend in other labworks of the same semester and degree, each with
   * those applicants only. `sameSemesterIndex` limits them to courses of the same semester index.
   */
  def rivalsOf(labwork: UUID, sameSemesterIndex: Boolean): Future[Vector[RivalEntry]] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    implicit val getRival: GetResult[RivalEntry] = GetResult(
      using
      r => RivalEntry(r.nextDate().localDate, r.nextTime().localTime, r.nextTime().localTime, r.<<[Seq[UUID]].toSet)
    )

    db.run(sql"""
      select s."DATE", s."START", s."END", array_agg(m."STUDENT")
      from "LABWORK" l
      join "COURSES" c on c."ID" = l."COURSE"
      join "LABWORK" o on o."SEMESTER" = l."SEMESTER" and o."DEGREE" = l."DEGREE" and o."ID" <> l."ID"
      join "COURSES" oc on oc."ID" = o."COURSE"
        and (not $sameSemesterIndex or oc."SEMESTER_INDEX" = c."SEMESTER_INDEX")
      join "SCHEDULE_ENTRY" s on s."LABWORK" = o."ID"
      join "GROUP_MEMBERSHIP" m on m."GROUP" = s."GROUP"
      where l."ID" = $labwork and exists (
        select from "LABWORKAPPLICATIONS" a
        where a."LABWORK" = l."ID" and a."APPLICANT" = m."STUDENT"
      )
      group by s."ID"
    """.as[RivalEntry])
  }

  /** Header data of the appointment page. */
  def details(course: UUID, scheduleEntry: UUID): Future[Option[RawJson]] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    db.run(sql"""
      select json_build_object(
        'id', s."ID",
        #${slot("s")},
        'labwork', json_build_object('label', l."LABEL"),
        'group', json_build_object('label', g."LABEL"),
        'room', #${roomLabel("r")},
        'supervisor', (
          select coalesce(json_agg(#${person("u")}), '[]') from "SCHEDULE_ENTRY_SUPERVISOR" v
          join "USERS" u on u."ID" = v."SUPERVISOR"
          where v."SCHEDULE_ENTRY" = s."ID"
        )
      )
      from "SCHEDULE_ENTRY" s
      join "LABWORK" l on l."ID" = s."LABWORK"
      join "GROUP" g on g."ID" = s."GROUP"
      join "ROOMS" r on r."ID" = s."ROOM"
      where s."ID" = $scheduleEntry and l."COURSE" = $course
    """.as[RawJson].headOption)
  }
}

final class ScheduleEntryDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext)
    extends ScheduleEntryDao
