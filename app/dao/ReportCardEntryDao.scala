package dao

import java.io.ByteArrayOutputStream
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.DatabaseExpander
import dao.helper.JsonSql
import dao.helper.TableFilter
import database._
import models._
import org.postgresql.PGConnection
import slick.jdbc.GetResult
import slick.jdbc.PostgresProfile
import slick.jdbc.PostgresProfile.api._
import slick.lifted.TableQuery
import utils.Ops.ensure

object ReportCardEntryDao {

  /**
   * What each card `r` has achieved as `marks`: its entry types, the passed ones and the points of all its types. Equal
   * integer values on different types each contribute to the total.
   */
  val marks: String =
    """cross join lateral (
      |  select array_agg("ENTRY_TYPE") as types, array_agg("ENTRY_TYPE") filter (where "BOOL") as passed,
      |    sum("INT") as points
      |  from "REPORT_CARD_ENTRY_TYPE" where "REPORT_CARD_ENTRY" = r."ID"
      |) marks""".stripMargin

  /** When and where `card` takes place as `current_slot`. Its latest move replaces the planned slot and room. */
  def currentSlot(card: String): String =
    s"""cross join lateral (
       |  select m."DATE", m."START", m."END", m."ROOM", m."LAST_MODIFIED" as since from "REPORT_CARD_RESCHEDULED" m
       |  where m."REPORT_CARD_ENTRY" = $card."ID"
       |  union all
       |  select $card."DATE", $card."START", $card."END", $card."ROOM", '-infinity'
       |  order by since desc limit 1
       |) current_slot""".stripMargin
}

trait ReportCardEntryDao extends AbstractDao[ReportCardEntryTable, ReportCardEntryDb, ReportCardEntry] {

  import ReportCardEntryDao._

  override val tableQuery = TableQuery[ReportCardEntryTable]

  val entryTypeQuery: TableQuery[ReportCardEntryTypeTable] = TableQuery[ReportCardEntryTypeTable]

  def attendeeEmailAddressesOf(labwork: UUID) = {
    val query = for {
      q <- rows.filter(e => TableFilter.labworkFilter(labwork).apply(e))
      u <- q.userFk
    } yield u.email

    db.run(query.distinct.result)
  }

  def numberOfStudents(course: UUID, labwork: UUID) = {
    val query = rows
      .filter(t => t.memberOfCourse(course) && t.labwork === labwork)
      .groupBy(_.user)
      .map(_._1)
      .length

    db.run(query.result)
  }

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
        join "REPORT_CARD_ENTRY" r on r."STUDENT" = m."STUDENT" and r."LABWORK" = slot."LABWORK"
          and (r."DATE", r."START", r."END", r."ROOM") = (slot."DATE", slot."START", slot."END", slot."ROOM")
        union
        select r.* from slot
        join "REPORT_CARD_RESCHEDULED" m
          on (m."DATE", m."START", m."END", m."ROOM") = (slot."DATE", slot."START", slot."END", slot."ROOM")
        join "REPORT_CARD_ENTRY" r on r."ID" = m."REPORT_CARD_ENTRY"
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
          where c."STUDENT" = r."STUDENT" and c."LABWORK" = r."LABWORK"
        ),
        'moved', (
          select case when (m."DATE", m."START", m."END", m."ROOM")
            = (slot."DATE", slot."START", slot."END", slot."ROOM") then 'in' else 'out' end
          from "REPORT_CARD_RESCHEDULED" m
          where m."REPORT_CARD_ENTRY" = r."ID"
          order by m."LAST_MODIFIED" desc limit 1
        )
      )), '[]')
      from cards r
      cross join slot
      join "LABWORK" l on l."ID" = r."LABWORK" and l."COURSE" = $course
      join "USERS" u on u."ID" = r."STUDENT"
    """.as[RawJson].head)
  }

  /** The report card of a student, with the moves and annotations of every entry. */
  def ofStudent(student: UUID, labwork: UUID): Future[RawJson] = {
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
          where m."REPORT_CARD_ENTRY" = r."ID"
        ),
        'annotations', #${AnnotationDao.annotations("r")}
      ) order by r."ASSIGNMENT_INDEX"), '[]')
      from "REPORT_CARD_ENTRY" r
      join "LABWORK" l on l."ID" = r."LABWORK"
      join "ROOMS" o on o."ID" = r."ROOM"
      where r."STUDENT" = $student and r."LABWORK" = $labwork
    """.as[RawJson].head)
  }

  /** Ids of everyone with a report card, to resolve the CampusIDs of a batch update. */
  def studentsOf(course: UUID, labwork: UUID): Future[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    db.run(sql"""
      select coalesce(json_agg(json_build_object('id', u."ID", 'campusId', u."CAMPUS_ID")), '[]')
      from "USERS" u
      where u."DISABLED_AT" is null and u."CAMPUS_ID" not in ('', '???') and u."ID" in (
        select r."STUDENT" from "REPORT_CARD_ENTRY" r
        join "LABWORK" l on l."ID" = r."LABWORK"
        where r."LABWORK" = $labwork and l."COURSE" = $course
      )
    """.as[RawJson].head)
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
        where l."COURSE" = $course and l."SEMESTER" = $semester
      ), slots as (
        select "DATE", "START", "END", "ROOM", count(distinct card) as members
        from (
          select "ID" as card, "DATE", "START", "END", "ROOM", true as ordinary from cards
          union all
          select cards."ID", m."DATE", m."START", m."END", m."ROOM", false from cards
          join "REPORT_CARD_RESCHEDULED" m on m."REPORT_CARD_ENTRY" = cards."ID"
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
      GetResult(using r => (r.<<, ReportCardSummary(r.<<, r.<<, r.<<, r.<<, r.<<, r.<<, r.<<)))

    db.run(sql"""
      select l."LABEL", coalesce(u."CAMPUS_ID", ''), u."LASTNAME", u."FIRSTNAME", coalesce(u."REGISTRATION_ID", ''),
        count(*) filter (where ${ReportCardEntryType.Attendance.entryType} = any(passed)),
        count(*) filter (where ${ReportCardEntryType.Certificate.entryType} = any(passed)),
        coalesce(sum(points) filter (where ${ReportCardEntryType.Bonus.entryType} = any(types)), 0)
      from "REPORT_CARD_ENTRY" r
      join "LABWORK" l on l."ID" = r."LABWORK"
      join "USERS" u on u."ID" = r."STUDENT"
      #$marks
      where l."ID" = $labwork and l."COURSE" = $course
      group by l."ID", u."ID"
      order by u."LASTNAME" collate "C", u."FIRSTNAME" collate "C"
    """.as[(String, ReportCardSummary)])
  }

  /**
   * The report cards of a labwork as CSV with a line per student and appointment. PostgreSQL writes the lines. The byte
   * order mark and the semicolons let a German Excel open them directly.
   */
  def csv(course: UUID, labwork: UUID): Future[Array[Byte]] = {
    // A spreadsheet must not run a text as a formula.
    def text(column: String) = s"""regexp_replace($column, '^[=+@\\t\\r-]', '''\\&')"""

    def mark(entryType: ReportCardEntryType) =
      s"""max(case "BOOL" when true then 'ja' when false then 'nein' else 'offen' end)
         |  filter (where "ENTRY_TYPE" = '${entryType.entryType}')""".stripMargin

    // COPY takes no parameters.
    val lines = s"""
      copy (
        select ${text(""" u."CAMPUS_ID" """)} as "CampusID", ${text(""" u."LASTNAME" """)} as "Nachname",
          ${text(""" u."FIRSTNAME" """)} as "Vorname", ${text(""" u."REGISTRATION_ID" """)} as "MatrikelNr",
          ${text("g.label")} as "Gruppe", r."ASSIGNMENT_INDEX" + 1 as "Nr", ${text(""" r."LABEL" """)} as "Bezeichnung",
          current_slot."DATE" as "Datum", to_char(current_slot."START", 'HH24:MI') as "Start",
          to_char(current_slot."END", 'HH24:MI') as "Ende", ${text(""" o."LABEL" """)} as "Raum",
          marks.attendance as "Anwesenheit", marks.certificate as "Testat", marks.bonus as "Bonus",
          marks.supplement as "Zusatzleistung",
          case e."PASSED" when true then 'ja' when false then 'nein' end as "Praktikum bestanden"
        from "REPORT_CARD_ENTRY" r
        join "USERS" u on u."ID" = r."STUDENT"
        ${currentSlot("r")}
        join "ROOMS" o on o."ID" = current_slot."ROOM"
        cross join lateral (
          select ${mark(ReportCardEntryType.Attendance)} as attendance,
            ${mark(ReportCardEntryType.Certificate)} as certificate,
            ${mark(ReportCardEntryType.Supplement)} as supplement,
            sum("INT") filter (where "ENTRY_TYPE" = '${ReportCardEntryType.Bonus.entryType}') as bonus
          from "REPORT_CARD_ENTRY_TYPE" where "REPORT_CARD_ENTRY" = r."ID"
        ) marks
        left join (
          select m."STUDENT", min(g."LABEL") as label
          from "GROUP" g join "GROUP_MEMBERSHIP" m on m."GROUP" = g."ID"
          where g."LABWORK" = '$labwork'
          group by m."STUDENT"
        ) g on g."STUDENT" = r."STUDENT"
        left join "REPORT_CARD_EVALUATION" e on e."LABWORK" = r."LABWORK" and e."STUDENT" = r."STUDENT"
        where r."LABWORK" = '$labwork'
        order by u."LASTNAME", u."FIRSTNAME", u."ID", r."ASSIGNMENT_INDEX"
      ) to stdout with (format csv, header, delimiter ';')
    """

    db.run(LabworkScope.check(course, labwork) >> SimpleDBIO { context =>
      val out = new ByteArrayOutputStream()
      out.writeBytes("\uFEFF".getBytes("UTF-8"))
      context.connection.unwrap(classOf[PGConnection]).getCopyAPI.copyOut(lines, out)
      out.toByteArray
    })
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
        (select count(*) from "SCHEDULE_ENTRY" where "LABWORK" = $labwork),
        (select count(*) from "ASSIGNMENT_ENTRY" where "LABWORK" = $labwork),
        exists (select from "REPORT_CARD_ENTRY" where "LABWORK" = $labwork)
    """.as[(Int, Int, Boolean)].head

    val insert = sql"""
      with appointments as (
        select m."STUDENT", s."DATE", s."START", s."END", s."ROOM",
          row_number() over (partition by m."STUDENT" order by s."DATE", s."START") as n
        from "SCHEDULE_ENTRY" s join "GROUP_MEMBERSHIP" m on m."GROUP" = s."GROUP"
        where s."LABWORK" = $labwork
      ), assignments as (
        select "ID" as assignment, "LABEL", "INDEX", row_number() over (order by "INDEX") as n
        from "ASSIGNMENT_ENTRY" where "LABWORK" = $labwork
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
      _                               <- LabworkScope.lock(course, labwork)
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
        from "REPORT_CARD_ENTRY" where "LABWORK" = $labwork
        group by "STUDENT"
        returning "ID"
      ), types as (
        insert into "REPORT_CARD_ENTRY_TYPE" ("ID", "REPORT_CARD_ENTRY", "ENTRY_TYPE", "INT", "LAST_MODIFIED")
        select gen_random_uuid(), cards."ID", entry_type, 0, localtimestamp
        from cards cross join unnest(${e.entryTypes.toList}) entry_type
      )
      select count(*) from cards
    """.as[Int].head

    transaction(LabworkScope.lock(course, labwork).andThen(DBIO.sequence(entries.map(append))).map(_.sum))
  }

  def withEntryTypes(
      query: Query[ReportCardEntryTable, ReportCardEntryDb, Seq]
  ): DBIOAction[Seq[ReportCardEntryDb], NoStream, Effect.Read] =
    query
      .joinLeft(entryTypeQuery)
      .on(_.id === _.reportCardEntry)
      .result
      .map(_.groupMap(_._1)(_._2).map { case (e, types) => e.copy(entryTypes = types.flatten.toSet) }.toSeq)

  protected override def toUniqueEntity(
      query: Query[ReportCardEntryTable, ReportCardEntryDb, Seq]
  ): Future[Seq[ReportCardEntry]] =
    db.run(withEntryTypes(query)).map(_.map(_.toUniqueEntity))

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

      override def expandCreationOf(entity: ReportCardEntryDb) =
        entryTypeQuery ++= entity.entryTypes

      override def expandUpdateOf(entity: ReportCardEntryDb) =
        DBIO.successful(()) // entry only
    }
  )
}

final class ReportCardEntryDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext)
    extends ReportCardEntryDao
