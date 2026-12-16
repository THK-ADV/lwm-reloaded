package dao

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.DatabaseExpander
import dao.helper.JsonSql
import database._
import models._
import models.genesis.RivalEntry
import models.genesis.SchedulePlan
import slick.jdbc.GetResult
import slick.jdbc.PostgresProfile
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._
import utils.Ops.ensure

trait ScheduleEntryDao extends AbstractDao[ScheduleEntryTable, ScheduleEntryDb, ScheduleEntryLike] {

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
      join (
        select g."ID", g."LABEL", count(m."ID") as size from "GROUP" g
        left join "GROUP_MEMBERSHIP" m on m."GROUP" = g."ID"
        where g."LABWORK" = $labwork
        group by g."ID"
      ) g on g."ID" = s."GROUP"
      where s."LABWORK" = $labwork and l."COURSE" = $course and s."INVALIDATED" is null
    """.as[RawJson].head
  }

  /** Creates the groups and appointments of a labwork that has none yet. */
  def createSchedule(course: UUID, plan: SchedulePlan): Future[RawJson] = {
    val groups  = plan.groups.map(g => GroupDb(g.label, plan.labwork, g.members, id = g.id))
    val entries = plan.entries.map { e =>
      ScheduleEntryDb(plan.labwork, e.start.sqlTime, e.end.sqlTime, e.date.sqlDate, e.room, e.supervisor, e.group)
    }

    transaction(
      for {
        _       <- LabworkScope.lock(course, plan.labwork)
        planned <- validGroups(plan.labwork).exists.result
        _       <- ensure(!planned, "labwork already has groups")
        _       <- ensure(entries.forall(e => groups.exists(_.id == e.group)), "every entry needs a group of the plan")
        _       <- groupQuery ++= groups
        _       <- groupMembershipQuery ++= groups.flatMap(g => g.members.map(GroupMembership(g.id, _)))
        _       <- tableQuery ++= entries
        _       <- scheduleEntrySupervisorQuery ++= entries
          .flatMap(e => e.supervisor.map(ScheduleEntrySupervisor(e.id, _)))
        schedule <- scheduleOf(course, plan.labwork)
      } yield schedule
    )
  }

  /** Invalidates the appointments and groups of a labwork. Returns the number of appointments. */
  def deleteSchedule(course: UUID, labwork: UUID): Future[Int] = {
    val now     = LocalDateTime.now.timestamp
    val entries = tableQuery.filter(e => e.labwork === labwork && e.isValid)
    val groups  = validGroups(labwork)

    transaction(
      for {
        _       <- LabworkScope.lock(course, labwork)
        _       <- scheduleEntrySupervisorQuery.filter(_.scheduleEntry in entries.map(_.id)).delete
        deleted <- entries.map(e => (e.lastModified, e.invalidated)).update((now, Some(now)))
        _       <- groupMembershipQuery.filter(_.group in groups.map(_.id)).delete
        _       <- groups.map(g => (g.lastModified, g.invalidated)).update((now, Some(now)))
      } yield deleted
    )
  }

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
      join "SEMESTERS" t on t."ID" = l."SEMESTER" and t."INVALIDATED" is null
      join "DEGREES" d on d."ID" = l."DEGREE" and d."INVALIDATED" is null
      join "COURSES" c on c."ID" = l."COURSE"
      join "LABWORK" o on o."SEMESTER" = l."SEMESTER" and o."DEGREE" = l."DEGREE" and o."ID" <> l."ID"
        and o."INVALIDATED" is null
      join "COURSES" oc on oc."ID" = o."COURSE"
        and (not $sameSemesterIndex or oc."SEMESTER_INDEX" = c."SEMESTER_INDEX" and oc."INVALIDATED" is null)
      join "SCHEDULE_ENTRY" s on s."LABWORK" = o."ID" and s."INVALIDATED" is null
      join "GROUP_MEMBERSHIP" m on m."GROUP" = s."GROUP"
      where l."ID" = $labwork and exists (
        select from "LABWORKAPPLICATIONS" a
        where a."LABWORK" = l."ID" and a."APPLICANT" = m."STUDENT" and a."INVALIDATED" is null
      )
      group by s."ID"
    """.as[RivalEntry])
  }

  private def validGroups(labwork: UUID) = groupQuery.filter(g => g.labwork === labwork && g.isValid)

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
      where s."ID" = $scheduleEntry and l."COURSE" = $course and s."INVALIDATED" is null
    """.as[RawJson].headOption)
  }

  protected override def toAtomic(
      query: Query[ScheduleEntryTable, ScheduleEntryDb, Seq]
  ): Future[Seq[ScheduleEntryLike]] =
    collectDependencies(query) {
      case ((e, r, lab, c, d, s, lec), g, subs) =>
        val labwork = {
          val course = CourseAtom(c.label, c.description, c.abbreviation, lec.toUniqueEntity, c.semesterIndex, c.id)
          LabworkAtom(
            lab.label,
            lab.description,
            s.toUniqueEntity,
            course,
            d.toUniqueEntity,
            lab.subscribable,
            lab.published,
            lab.id
          )
        }

        ScheduleEntryAtom(
          labwork,
          e.start.localTime,
          e.end.localTime,
          e.date.localDate,
          r.toUniqueEntity,
          subs.map(_._2.toUniqueEntity).toSet,
          g.toUniqueEntity,
          e.id
        )
    }

  protected override def toUniqueEntity(
      query: Query[ScheduleEntryTable, ScheduleEntryDb, Seq]
  ): Future[Seq[ScheduleEntryLike]] =
    collectDependencies(query) {
      case ((e, _, _, _, _, _, _), _, subs) =>
        ScheduleEntry(
          e.labwork,
          e.start.localTime,
          e.end.localTime,
          e.date.localDate,
          e.room,
          subs.map(_._1.supervisor).toSet,
          e.group,
          e.id
        )
    }

  protected override def existsQuery(entity: ScheduleEntryDb): Query[ScheduleEntryTable, ScheduleEntryDb, Seq] = {
    filterValidOnly(_.id === entity.id)
  }

  protected override def shouldUpdate(existing: ScheduleEntryDb, toUpdate: ScheduleEntryDb): Boolean = {
    existing.labwork == toUpdate.labwork && existing.group == toUpdate.group
  }

  private def collectDependencies(query: Query[ScheduleEntryTable, ScheduleEntryDb, Seq])(
      build: (
          (ScheduleEntryDb, RoomDb, LabworkDb, CourseDb, DegreeDb, SemesterDb, UserDb),
          GroupDb,
          Seq[(ScheduleEntrySupervisor, UserDb)]
      ) => ScheduleEntryLike
  ) = {
    val mandatory = for {
      q   <- query
      r   <- q.roomFk
      g   <- q.groupFk
      l   <- q.labworkFk
      c   <- l.courseFk
      d   <- l.degreeFk
      s   <- l.semesterFk
      lec <- c.userFk
    } yield (q, r, g, l, c, d, s, lec)

    val supervisors = for {
      s <- scheduleEntrySupervisorQuery
      u <- s.userFk
    } yield (s, u)

    val group = groupQuery.joinLeft(groupMembershipQuery).on(_.id === _.group)

    val action = mandatory
      .joinLeft(supervisors)
      .on(_._1.id === _._1.scheduleEntry)
      .joinLeft(group)
      .on(_._1._1.group === _._1.id)
      .result
      .map(
        _.groupBy(_._1._1._1.id)
          .map {
            case (_, dependencies) =>
              val (((se, r, g, l, c, d, s, lec), _), _) = dependencies.head
              val sups                                  = dependencies.flatMap(_._1._2)
              val gm                                    = dependencies.flatMap(_._2.flatMap(_._2))

              build((se, r, l, c, d, s, lec), g.copy(members = gm.map(_.student).toSet), sups)
          }
          .toSeq
      )

    db.run(action)
  }

  protected override val databaseExpander: Option[DatabaseExpander[ScheduleEntryDb]] = Some(
    new DatabaseExpander[ScheduleEntryDb] {
      override def expandCreationOf[E <: Effect](entities: ScheduleEntryDb*) =
        for {
          _ <- scheduleEntrySupervisorQuery ++= entities.flatMap { e =>
            e.supervisor.map(u => ScheduleEntrySupervisor(e.id, u))
          }
        } yield entities

      override def expandDeleteOf(entity: ScheduleEntryDb) =
        for {
          _ <- scheduleEntrySupervisorQuery.filter(_.scheduleEntry === entity.id).delete
        } yield entity

      override def expandUpdateOf(entity: ScheduleEntryDb) =
        for {
          d <- expandDeleteOf(entity)
          c <- expandCreationOf(d)
        } yield c.head
    }
  )

  protected override val schemas: List[PostgresProfile.DDL] = List(
    tableQuery.schema,
    scheduleEntrySupervisorQuery.schema
  )
}

final class ScheduleEntryDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext)
    extends ScheduleEntryDao
