package dao

import java.sql.Date
import java.time.LocalDate
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql
import database.helper.LdapUserStatus.StudentStatus
import models.RawJson
import slick.jdbc.PostgresProfile.api._

trait DashboardDao {

  /** The landing page of a user in the current semester. Its content depends on whether the user is a student. */
  def dashboard(systemId: String, ownEntriesOnly: Boolean): Future[RawJson]
}

/**
 * Appointments and report cards are grouped by labwork, so that the labwork and its course are sent once instead of with
 * every calendar entry. All fragments refer to the single row of `viewer`.
 */
final class DashboardDaoImpl @Inject() (db: Database, private implicit val executionContext: ExecutionContext)
    extends DashboardDao {

  import JsonSql._

  private val labworkWithCourse =
    """'id', l."ID", 'label', l."LABEL", 'course', json_build_object('id', c."ID", 'abbreviation', c."ABBREVIATION")"""

  /** Schedule entries of the courses the user has an authority for. */
  private val schedules =
    s"""(
      select coalesce(json_agg(x.labwork order by x.first), '[]') from (
        select min(e."DATE" + e."START") as first, json_build_object($labworkWithCourse, 'entries', json_agg(
          json_build_object(
            'id', e."ID",
            ${slot("e")},
            'room', r."LABEL",
            'group', g."LABEL",
            'supervisors', (
              select string_agg(left(u."FIRSTNAME", 1) || '. ' || u."LASTNAME", ', ' order by u."LASTNAME")
              from "SCHEDULE_ENTRY_SUPERVISOR" v join "USERS" u on u."ID" = v."SUPERVISOR"
              where v."SCHEDULE_ENTRY" = e."ID"
            )
          )
        )) as labwork
        from "SCHEDULE_ENTRY" e
        join "LABWORK" l on l."ID" = e."LABWORK"
        join "COURSES" c on c."ID" = l."COURSE"
        join "ROOMS" r on r."ID" = e."ROOM"
        join "GROUP" g on g."ID" = e."GROUP"
        where e."INVALIDATED" is null and l."SEMESTER" = viewer."SEMESTER"
          and l."COURSE" in (
            select a."COURSE" from "AUTHORITIES" a where a."USER" = viewer."ID" and a."INVALIDATED" is null
          )
          and (not viewer.own_entries_only or exists (
            select from "SCHEDULE_ENTRY_SUPERVISOR" v
            where v."SCHEDULE_ENTRY" = e."ID" and v."SUPERVISOR" = viewer."ID"
          ))
        group by l."ID", c."ID"
      ) x
    )"""

  private val labworksToApplyFor =
    """(
      select coalesce(json_agg(json_build_object('id', l."ID", 'label', l."LABEL", 'description', l."DESCRIPTION",
        'subscribable', l."SUBSCRIBABLE", 'published', l."PUBLISHED", 'degree', json_build_object('id', l."DEGREE")
      ) order by l."LABEL"), '[]')
      from "LABWORK" l
      where l."SEMESTER" = viewer."SEMESTER" and l."DEGREE" = viewer."ENROLLMENT" and l."INVALIDATED" is null
    )"""

  private val labworkApplications =
    s"""(
      select coalesce(json_agg(json_build_object(
        'id', a."ID",
        'lastModified', ${lastModified("a")},
        'labwork', json_build_object('id', l."ID", 'course', l."COURSE"),
        'friends', (
          select coalesce(json_agg(json_build_object('id', f."FRIEND")), '[]') from "LABWORKAPPLICATION_FRIEND" f
          where f."LABWORKAPPLICATION" = a."ID"
        )
      ) order by a."LAST_MODIFIED"), '[]')
      from "LABWORKAPPLICATIONS" a
      join "LABWORK" l on l."ID" = a."LABWORK"
      where a."APPLICANT" = viewer."ID" and a."INVALIDATED" is null and l."SEMESTER" = viewer."SEMESTER"
    )"""

  /** Published report cards with the group of the student. The latest move of an entry replaces its planned slot. */
  private val reportCards =
    s"""(
      select coalesce(json_agg(x.labwork order by x.first), '[]') from (
        select min(e."DATE" + e."START") as first, json_build_object($labworkWithCourse,
          'group', (
            select min(g."LABEL") from "GROUP" g
            join "GROUP_MEMBERSHIP" m on m."GROUP" = g."ID"
            where g."LABWORK" = l."ID" and m."STUDENT" = viewer."ID" and g."INVALIDATED" is null
          ),
          'entries', json_agg(json_build_object(
            'label', e."LABEL", 'assignmentIndex', e."ASSIGNMENT_INDEX", ${slot("current_slot")}, 'room', r."LABEL"
          ))
        ) as labwork
        from "REPORT_CARD_ENTRY" e
        join "LABWORK" l on l."ID" = e."LABWORK"
        join "COURSES" c on c."ID" = l."COURSE"
        join "ROOMS" r on r."ID" = e."ROOM"
        cross join lateral (
          select m."DATE", m."START", m."END", m."LAST_MODIFIED" as since from "REPORT_CARD_RESCHEDULED" m
          where m."REPORT_CARD_ENTRY" = e."ID" and m."INVALIDATED" is null
          union all
          select e."DATE", e."START", e."END", '-infinity'
          order by since desc limit 1
        ) current_slot
        where e."STUDENT" = viewer."ID" and e."INVALIDATED" is null
          and l."SEMESTER" = viewer."SEMESTER" and l."PUBLISHED"
        group by l."ID", c."ID"
      ) x
    )"""

  /** A labwork is passed if all of its evaluations are. */
  private val evaluationResults =
    """(
      select coalesce(json_agg(json_build_object(
        'course', c."ABBREVIATION", 'semester', s."ABBREVIATION", 'passed', e.passed, 'bonus', e.bonus
      ) order by s."START", c."ABBREVIATION"), '[]')
      from (
        select "LABWORK", bool_and("BOOL") as passed, sum("INT") as bonus from "REPORT_CARD_EVALUATION"
        where "STUDENT" = viewer."ID" and "INVALIDATED" is null
        group by "LABWORK"
      ) e
      join "LABWORK" l on l."ID" = e."LABWORK"
      join "COURSES" c on c."ID" = l."COURSE"
      join "SEMESTERS" s on s."ID" = l."SEMESTER"
    )"""

  override def dashboard(systemId: String, ownEntriesOnly: Boolean): Future[RawJson] = {
    val today = Date.valueOf(LocalDate.now)

    // `lower` selects the index, the exact comparison the user.
    db.run(sql"""
      with viewer as materialized (
        select u."ID", u."STATUS", u."ENROLLMENT", $ownEntriesOnly as own_entries_only, s."ID" as "SEMESTER",
          json_build_object('label', s."LABEL", 'start', s."START", 'end', s."END") as semester
        from "USERS" u cross join "SEMESTERS" s
        where lower(u."SYSTEM_ID") = lower($systemId) and u."SYSTEM_ID" = $systemId and u."INVALIDATED" is null
          and $today between s."START" and s."END" and s."INVALIDATED" is null
        limit 1
      )
      select case when viewer."STATUS" = ${StudentStatus.label} then json_build_object(
        'user', json_build_object('id', viewer."ID"),
        'semester', viewer.semester,
        'labworks', #$labworksToApplyFor,
        'labworkApplications', #$labworkApplications,
        'reportCards', #$reportCards,
        'evaluationResults', #$evaluationResults,
        'schedules', #$schedules
      ) else json_build_object(
        'semester', viewer.semester,
        'schedules', #$schedules
      ) end
      from viewer
    """.as[RawJson].headOption)
      .map(_.getOrElse(throw new NoSuchElementException(s"no user with systemId $systemId or no current semester")))
  }
}
