package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.DatabaseExpander
import dao.helper.JsonSql
import dao.helper.TableFilter
import database._
import database.LabworkDb
import database.ReportCardEntryDb
import database.RoomDb
import database.UserDb
import models._
import slick.jdbc.GetResult
import slick.jdbc.PostgresProfile
import slick.jdbc.PostgresProfile.api._
import slick.lifted.Rep
import slick.lifted.TableQuery
import utils.date.DateTimeOps._

object ReportCardEntryDao {

  /**
   * What each card `r` has achieved as `marks`: its entry types, the passed ones and the points of all its types. The
   * lookup per card stays cheap however many old cards the table holds.
   */
  val marks: String =
    """cross join lateral (
      |  select array_agg("ENTRY_TYPE") as types, array_agg("ENTRY_TYPE") filter (where "BOOL") as passed,
      |    sum("INT") as points
      |  from "REPORT_CARD_ENTRY_TYPE" where "REPORT_CARD_ENTRY" = r."ID"
      |) marks""".stripMargin

  /** Serialises writes that depend on what a labwork already holds. Fails if the course has no such labwork. */
  def lockLabwork(course: UUID, labwork: UUID)(implicit ctx: ExecutionContext): DBIO[Unit] = {
    import JsonSql._

    sql"""select "ID" from "LABWORK" where "ID" = $labwork and "COURSE" = $course for no key update"""
      .as[UUID]
      .headOption
      .flatMap(l => ensure(l.isDefined, "labwork not found in course"))
  }

  private def ensure(condition: Boolean, message: => String): DBIO[Unit] =
    if (condition) DBIO.successful(()) else DBIO.failed(new Throwable(message))
}

trait ReportCardEntryDao extends AbstractDao[ReportCardEntryTable, ReportCardEntryDb, ReportCardEntryLike] {

  import ReportCardEntryDao._

  override val tableQuery = TableQuery[ReportCardEntryTable]

  val entryTypeQuery: TableQuery[ReportCardEntryTypeTable]     = TableQuery[ReportCardEntryTypeTable]
  val rescheduledQuery: TableQuery[ReportCardRescheduledTable] = TableQuery[ReportCardRescheduledTable]

  def attendeeEmailAddressesOf(labwork: UUID) = {
    val query = for {
      q <- filterValidOnly(e => TableFilter.labworkFilter(labwork).apply(e))
      u <- q.userFk
    } yield u.email

    db.run(query.distinct.result)
  }

  def numberOfStudents(course: UUID, labwork: UUID) = {
    val query = filterValidOnly(t => t.memberOfCourse(course) && t.labwork === labwork)
      .groupBy(_.user)
      .map(_._1)
      .length

    db.run(query.result)
  }

  protected override def toAtomic(
      query: Query[ReportCardEntryTable, ReportCardEntryDb, Seq]
  ): Future[Seq[ReportCardEntryLike]] =
    collectDependencies(query) {
      case (e, l, s, u) => makeAtomicModel(e, l, s, u)
    }

  override def toUniqueEntity(
      query: Query[ReportCardEntryTable, ReportCardEntryDb, Seq]
  ): Future[Seq[ReportCardEntryLike]] =
    collectDependencies(query) {
      case (e, _, _, _) => e.toUniqueEntity
    }

  private def baseQuery(query: Query[ReportCardEntryTable, ReportCardEntryDb, Seq]) =
    for {
      (q, ts) <- query.joinLeft(entryTypeQuery).on(_.id === _.reportCardEntry) if q.isValid
      l       <- q.labworkFk
      s       <- q.userFk
      r       <- q.roomFk
    } yield (q, l, s, r, ts)

  /**
   * Participants of an appointment: cards of the group at this slot and cards that were moved into it. `moved` compares
   * the latest reschedule of a card with the slot.
   */
  def participantsOf(course: UUID, scheduleEntry: UUID): Future[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    db.run(sql"""
      with slot as materialized (
        select s.* from "SCHEDULE_ENTRY" s
        join "LABWORK" l on l."ID" = s."LABWORK"
        where s."ID" = $scheduleEntry and l."COURSE" = $course
      ), cards as materialized (
        select r.* from slot
        join "GROUP_MEMBERSHIP" m on m."GROUP" = slot."GROUP"
        join "REPORT_CARD_ENTRY" r on r."STUDENT" = m."STUDENT"
          and (r."DATE", r."START", r."END", r."ROOM") = (slot."DATE", slot."START", slot."END", slot."ROOM")
        where r."INVALIDATED" is null
        union
        select r.* from slot
        join "REPORT_CARD_RESCHEDULED" m
          on (m."DATE", m."START", m."END", m."ROOM") = (slot."DATE", slot."START", slot."END", slot."ROOM")
        join "REPORT_CARD_ENTRY" r on r."ID" = m."REPORT_CARD_ENTRY"
        where r."INVALIDATED" is null
      )
      select coalesce(json_agg(json_build_object(
        'entry', json_build_object(
          'id', r."ID",
          'label', r."LABEL",
          'assignmentIndex', r."ASSIGNMENT_INDEX",
          'labwork', json_build_object('course', l."COURSE"),
          'student', #${person("u")},
          'entryTypes', #${entryTypes("r")}
        ),
        'annotations', (
          select count(*) from "REPORT_CARD_ENTRY" c
          join "ANNOTATIONS" a on a."REPORT_CARD_ENTRY" = c."ID"
          where c."STUDENT" = r."STUDENT" and c."LABWORK" = r."LABWORK" and a."INVALIDATED" is null
        ),
        'moved', (
          select case when (m."DATE", m."START", m."END", m."ROOM")
            = (slot."DATE", slot."START", slot."END", slot."ROOM") then 'in' else 'out' end
          from "REPORT_CARD_RESCHEDULED" m
          where m."REPORT_CARD_ENTRY" = r."ID" and m."INVALIDATED" is null
          order by m."LAST_MODIFIED" desc limit 1
        )
      )), '[]')
      from cards r
      cross join slot
      join "LABWORK" l on l."ID" = r."LABWORK"
      join "USERS" u on u."ID" = r."STUDENT"
    """.as[RawJson].head)
  }

  /** The report card of the student the token belongs to, with the moves and annotations of every entry. */
  def ofStudent(systemId: String, labwork: UUID): Future[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    db.run(sql"""
      select coalesce(json_agg(json_build_object(
        'entry', json_build_object(
          'id', r."ID",
          'label', r."LABEL",
          'assignmentIndex', r."ASSIGNMENT_INDEX",
          #${slot("r")},
          'room', #${roomLabel("o")},
          'labwork', json_build_object('label', l."LABEL", 'course', l."COURSE"),
          'entryTypes', #${entryTypes("r")}
        ),
        'reschedules', (
          select coalesce(json_agg(json_build_object(
            'id', m."ID",
            #${slot("m")},
            'room', #${roomLabel("mo")},
            'reason', m."REASON",
            'lastModified', #${lastModified("m")}
          ) order by m."LAST_MODIFIED"), '[]')
          from "REPORT_CARD_RESCHEDULED" m join "ROOMS" mo on mo."ID" = m."ROOM"
          where m."REPORT_CARD_ENTRY" = r."ID" and m."INVALIDATED" is null
        ),
        'annotations', #${AnnotationDao.annotations("r")}
      ) order by r."ASSIGNMENT_INDEX"), '[]')
      from "REPORT_CARD_ENTRY" r
      join "USERS" u on u."ID" = r."STUDENT"
      join "LABWORK" l on l."ID" = r."LABWORK"
      join "ROOMS" o on o."ID" = r."ROOM"
      where lower(u."SYSTEM_ID") = lower($systemId) and r."LABWORK" = $labwork and r."INVALIDATED" is null
    """.as[RawJson].head)
  }

  /** Ids of everyone with a report card, to resolve the GMIDs of a batch update. */
  def studentsOf(course: UUID, labwork: UUID): Future[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    db.run(sql"""
      select coalesce(json_agg(json_build_object('id', u."ID", 'systemId', u."SYSTEM_ID")), '[]')
      from "USERS" u
      where u."ID" in (
        select r."STUDENT" from "REPORT_CARD_ENTRY" r
        join "LABWORK" l on l."ID" = r."LABWORK"
        where r."LABWORK" = $labwork and l."COURSE" = $course and r."INVALIDATED" is null
      )
    """.as[RawJson].head)
  }

  /** How many cards of each assignment exist, were attended and certified, per labwork of a course in a semester. */
  def statistics(course: UUID, semester: UUID): Future[Option[RawJson]] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    db.run(sql"""
      with assignments as (
        select l."LABEL", r."LABWORK", r."ASSIGNMENT_INDEX", count(*) as total,
          count(*) filter (where ${ReportCardEntryType.Attendance.entryType} = any(passed)) as attended,
          count(*) filter (where ${ReportCardEntryType.Certificate.entryType} = any(passed)) as certified
        from "REPORT_CARD_ENTRY" r
        join "LABWORK" l on l."ID" = r."LABWORK"
        #$marks
        where l."COURSE" = $course and l."SEMESTER" = $semester and r."INVALIDATED" is null
        group by l."ID", r."LABWORK", r."ASSIGNMENT_INDEX"
      ), labworks as (
        select "LABEL", json_agg(json_build_object(
          'index', "ASSIGNMENT_INDEX", 'total', total, 'attended', attended, 'certified', certified
        ) order by "ASSIGNMENT_INDEX") as assignments
        from assignments group by "LABWORK", "LABEL"
      )
      select json_build_object(
        'course', c."ABBREVIATION",
        'semester', s."ABBREVIATION",
        'labworks', (
          select coalesce(json_agg(json_build_object('label', "LABEL", 'assignments', assignments) order by "LABEL"), '[]')
          from labworks
        )
      )
      from "COURSES" c cross join "SEMESTERS" s
      where c."ID" = $course and s."ID" = $semester
    """.as[RawJson].headOption)
  }

  /**
   * Upcoming slots of a course in a semester. The members of a slot are the cards which take place there, either
   * ordinary or rescheduled into it. Those who were rescheduled out still count.
   */
  def rescheduleCandidates(course: UUID, semester: UUID): Future[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    db.run(sql"""
      with cards as materialized (
        select r.* from "REPORT_CARD_ENTRY" r
        join "LABWORK" l on l."ID" = r."LABWORK"
        where l."COURSE" = $course and l."SEMESTER" = $semester and r."INVALIDATED" is null
      ), slots as (
        select "DATE", "START", "END", "ROOM", count(distinct card) as members
        from (
          select "ID" as card, "DATE", "START", "END", "ROOM", true as ordinary from cards
          union all
          select cards."ID", m."DATE", m."START", m."END", m."ROOM", false from cards
          join "REPORT_CARD_RESCHEDULED" m on m."REPORT_CARD_ENTRY" = cards."ID" and m."INVALIDATED" is null
        ) appointments
        where "DATE" >= current_date
        group by "DATE", "START", "END", "ROOM"
        having bool_or(ordinary)
      )
      select coalesce(json_agg(json_build_object(#${slot("s")}, 'room', #${roomLabel("o")}, 'members', s.members)
        order by s."DATE", s."START", s."END", o."LABEL"), '[]')
      from slots s join "ROOMS" o on o."ID" = s."ROOM"
    """.as[RawJson].head)
  }

  /** The label of the labwork next to what each student has achieved in it, sorted by name. */
  def summaries(course: UUID, labwork: UUID): Future[Seq[(String, ReportCardSummary)]] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    implicit val getSummary: GetResult[(String, ReportCardSummary)] =
      GetResult(r => (r.<<, ReportCardSummary(r.<<, r.<<, r.<<, r.<<, r.<<, r.<<, r.<<)))

    db.run(sql"""
      select l."LABEL", u."SYSTEM_ID", u."LASTNAME", u."FIRSTNAME", coalesce(u."REGISTRATION_ID", ''),
        count(*) filter (where ${ReportCardEntryType.Attendance.entryType} = any(passed)),
        count(*) filter (where ${ReportCardEntryType.Certificate.entryType} = any(passed)),
        coalesce(sum(points) filter (where ${ReportCardEntryType.Bonus.entryType} = any(types)), 0)
      from "REPORT_CARD_ENTRY" r
      join "LABWORK" l on l."ID" = r."LABWORK"
      join "USERS" u on u."ID" = r."STUDENT"
      #$marks
      where l."ID" = $labwork and l."COURSE" = $course and r."INVALIDATED" is null
      group by l."ID", u."ID"
      order by u."LASTNAME" collate "C", u."FIRSTNAME" collate "C"
    """.as[(String, ReportCardSummary)])
  }

  /**
   * Creates the report cards of a labwork and returns the number of students who got one. The appointments of a student
   * are assigned to the assignments in chronological order. Nothing is written if the labwork has report cards already.
   */
  def createFromSchedule(course: UUID, labwork: UUID): Future[Int] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    val preconditions = sql"""
      select
        (select count(*) from "SCHEDULE_ENTRY" where "LABWORK" = $labwork and "INVALIDATED" is null),
        (select count(*) from "ASSIGNMENT_ENTRY" where "LABWORK" = $labwork and "INVALIDATED" is null),
        exists (select from "REPORT_CARD_ENTRY" where "LABWORK" = $labwork and "INVALIDATED" is null)
    """.as[(Int, Int, Boolean)].head

    val insert = sql"""
      with appointments as (
        select m."STUDENT", s."DATE", s."START", s."END", s."ROOM",
          row_number() over (partition by m."STUDENT" order by s."DATE", s."START") as n
        from "SCHEDULE_ENTRY" s join "GROUP_MEMBERSHIP" m on m."GROUP" = s."GROUP"
        where s."LABWORK" = $labwork and s."INVALIDATED" is null
      ), assignments as (
        select "ID" as assignment, "LABEL", "INDEX", row_number() over (order by "INDEX") as n
        from "ASSIGNMENT_ENTRY" where "LABWORK" = $labwork and "INVALIDATED" is null
      ), cards as materialized (
        select gen_random_uuid() as card, * from appointments join assignments using (n)
      ), entries as (
        insert into "REPORT_CARD_ENTRY"
          ("ID", "STUDENT", "LABWORK", "LABEL", "DATE", "START", "END", "ROOM", "ASSIGNMENT_INDEX", "LAST_MODIFIED")
        select card, "STUDENT", $labwork, "LABEL", "DATE", "START", "END", "ROOM", "INDEX", localtimestamp from cards
      ), types as (
        insert into "REPORT_CARD_ENTRY_TYPE" ("ID", "REPORT_CARD_ENTRY", "ENTRY_TYPE", "INT", "LAST_MODIFIED")
        select gen_random_uuid(), card, t."ENTRY_TYPE", 0, localtimestamp
        from cards join "ASSIGNMENT_ENTRY_TYPE" t on t."ASSIGNMENT_ENTRY" = assignment
      )
      select count(distinct "STUDENT") from cards
    """.as[Int].head

    transaction(for {
      _                               <- lockLabwork(course, labwork)
      (schedules, assignments, exist) <- preconditions
      _                               <- ensure(!exist, "the labwork already has report cards")
      _                               <- ensure(
        schedules > 0 && assignments > 0,
        "can't generate report card entries if either schedule entries or assignment are empty"
      )
      _ <- ensure(
        schedules % assignments == 0,
        s"can't distribute $assignments assignment entries over $schedules schedule entries"
      )
      students <- insert
    } yield students)
  }

  /** Appends the entries to every report card of the labwork, in the given order. Returns the number of new cards. */
  def extend(course: UUID, labwork: UUID, entries: List[ReportCardEntryDescription]): Future[Int] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    def append(e: ReportCardEntryDescription) =
      sql"""
      with cards as (
        insert into "REPORT_CARD_ENTRY"
          ("ID", "STUDENT", "LABWORK", "LABEL", "DATE", "START", "END", "ROOM", "ASSIGNMENT_INDEX", "LAST_MODIFIED")
        select gen_random_uuid(), "STUDENT", $labwork, ${e.label}, ${e.date.toString}::date, ${e.start.toString}::time,
          ${e.end.toString}::time, ${e.room}, max("ASSIGNMENT_INDEX") + 1, localtimestamp
        from "REPORT_CARD_ENTRY" where "LABWORK" = $labwork and "INVALIDATED" is null
        group by "STUDENT"
        returning "ID"
      ), types as (
        insert into "REPORT_CARD_ENTRY_TYPE" ("ID", "REPORT_CARD_ENTRY", "ENTRY_TYPE", "INT", "LAST_MODIFIED")
        select gen_random_uuid(), cards."ID", entry_type, 0, localtimestamp
        from cards cross join unnest(${e.entryTypes.toList}) entry_type
      )
      select count(*) from cards
    """.as[Int].head

    transaction(lockLabwork(course, labwork).andThen(DBIO.sequence(entries.map(append))).map(_.sum))
  }

  /** Invalidates all report cards of the labwork and drops their entry types. Returns the number of cards. */
  def invalidateOf(course: UUID, labwork: UUID): Future[Int] = {
    import JsonSql._

    db.run(sql"""
      with cards as (
        update "REPORT_CARD_ENTRY" r set "INVALIDATED" = localtimestamp, "LAST_MODIFIED" = localtimestamp
        from "LABWORK" l
        where l."ID" = r."LABWORK" and l."ID" = $labwork and l."COURSE" = $course and r."INVALIDATED" is null
        returning r."ID"
      ), types as (
        delete from "REPORT_CARD_ENTRY_TYPE" t using cards where t."REPORT_CARD_ENTRY" = cards."ID"
      )
      select count(*) from cards
    """.as[Int].head)
  }

  private def makeEntry(rts: Seq[(ReportCardEntryDb, LabworkDb, UserDb, RoomDb, Option[ReportCardEntryTypeDb])]) = {
    val (e, l, u, r, _) = rts.head
    (e.copy(entryTypes = rts.flatMap(_._5).toSet), l, u, r)
  }

  private def makeAtomicModel(
      entry: ReportCardEntryDb,
      labwork: LabworkDb,
      student: UserDb,
      room: RoomDb
  ): ReportCardEntryLike =
    ReportCardEntryAtom(
      student.toUniqueEntity,
      labwork.toUniqueEntity,
      entry.label,
      entry.date.localDate,
      entry.start.localTime,
      entry.end.localTime,
      room.toUniqueEntity,
      entry.entryTypes.map(_.toUniqueEntity),
      entry.assignmentIndex,
      entry.id
    )

  private def collectDependencies(
      query: Query[ReportCardEntryTable, ReportCardEntryDb, Seq]
  )(build: ((ReportCardEntryDb, LabworkDb, UserDb, RoomDb)) => ReportCardEntryLike) = {
    val action = baseQuery(query).result.map(
      _.groupBy(_._1.id)
        .map {
          case (_, dependencies) =>
            build(makeEntry(dependencies))
        }
        .toSeq
    )

    db.run(action)
  }

  def withEntryTypes(
      preds: List[ReportCardEntryTable => Rep[Boolean]]
  ): DBIOAction[Seq[ReportCardEntryDb], NoStream, Effect.Read] =
    filterBy(preds)
      .joinLeft(entryTypeQuery)
      .on(_.id === _.reportCardEntry)
      .result
      .map(
        _.groupBy(_._1.id)
          .map {
            case (_, rows) =>
              rows.head._1.copy(entryTypes = rows.iterator.flatMap(_._2).toSet)
          }
          .toSeq
      )

  protected override def existsQuery(entity: ReportCardEntryDb): Query[ReportCardEntryTable, ReportCardEntryDb, Seq] = {
    filterBy(
      List(
        TableFilter.labworkFilter(entity.labwork),
        TableFilter.userFilter(entity.student),
        (e: ReportCardEntryTable) => e.assignmentIndex === entity.assignmentIndex
      )
    )
  }

  protected override def shouldUpdate(existing: ReportCardEntryDb, toUpdate: ReportCardEntryDb): Boolean = {
    existing.assignmentIndex == toUpdate.assignmentIndex &&
    existing.labwork == toUpdate.labwork &&
    existing.student == toUpdate.student
  }

  protected override val databaseExpander: Option[DatabaseExpander[ReportCardEntryDb]] = Some(
    new DatabaseExpander[ReportCardEntryDb] {

      override def expandCreationOf[E <: Effect](
          entities: ReportCardEntryDb*
      ): DBIOAction[Seq[ReportCardEntryDb], NoStream, Effect.Write & Any] = {
        for {
          _ <- entryTypeQuery ++= entities.flatMap(_.entryTypes)
        } yield entities
      }

      override def expandDeleteOf(entity: ReportCardEntryDb) = {
        for {
          _ <- entryTypeQuery.filter(t => t.reportCardEntry === entity.id).delete
        } yield entity
      }

      override def expandUpdateOf(entity: ReportCardEntryDb) =
        DBIO.successful(entity) // entry only
    }
  )

  protected override val schemas: List[PostgresProfile.DDL] = List(
    tableQuery.schema,
    entryTypeQuery.schema
  )
}

final class ReportCardEntryDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext)
    extends ReportCardEntryDao
