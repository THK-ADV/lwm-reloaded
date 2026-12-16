package dao

import java.sql.Date
import java.time.LocalDate
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql
import models.RawJson
import security.LWMRole.Admin
import slick.jdbc.PostgresProfile.api._

trait StudentSearchDao {

  /**
   * The report cards of a student, as far as the searching user may see them:
   *   - admins see all of them
   *   - employees and lecturers see those of courses they have an authority for
   *   - students (assistants) see those of courses they have an authority for in the current semester
   *
   * Fails if the searching user is neither an admin nor has an authority for any course.
   */
  def reportCards(systemId: String, student: UUID): Future[RawJson]
}

final class StudentSearchDaoImpl @Inject() (db: Database, private implicit val executionContext: ExecutionContext)
    extends StudentSearchDao {

  import JsonSql._

  override def reportCards(systemId: String, student: UUID): Future[RawJson] = {
    val today = Date.valueOf(LocalDate.now)

    // `lower` selects the index, the exact comparison the user.
    db.run(sql"""
      with viewer as materialized (
        select u."STATUS", s."ID" as "SEMESTER",
          exists (
            select from "AUTHORITIES" a join "ROLES" r on r."ID" = a."ROLE"
            where a."USER" = u."ID" and a."INVALIDATED" is null and r."LABEL" = ${Admin.label}
          ) as is_admin,
          array(
            select a."COURSE" from "AUTHORITIES" a
            where a."USER" = u."ID" and a."INVALIDATED" is null and a."COURSE" is not null
          ) as courses
        from "USERS" u cross join "SEMESTERS" s
        where lower(u."SYSTEM_ID") = lower($systemId) and u."SYSTEM_ID" = $systemId and u."INVALIDATED" is null
          and $today between s."START" and s."END" and s."INVALIDATED" is null
        limit 1
      )
      select json_build_object(
        'user', json_build_object('id', st."ID", 'systemId', st."SYSTEM_ID", 'lastname', st."LASTNAME",
          'firstname', st."FIRSTNAME", 'email', st."EMAIL",
          'enrollment', (select d."LABEL" from "DEGREES" d where d."ID" = st."ENROLLMENT")),
        'semester', viewer."SEMESTER",
        'courses', (
          select coalesce(json_agg(x.course order by x.is_current desc, x."ABBREVIATION"), '[]') from (
            select c."ABBREVIATION", bool_or(l."SEMESTER" = viewer."SEMESTER") as is_current, json_build_object(
              'id', c."ID",
              'abbreviation', c."ABBREVIATION",
              'labworks', json_agg(json_build_object(
                'label', l."LABEL",
                'semester', json_build_object('id', s."ID", 'abbreviation', s."ABBREVIATION"),
                'reportCardEntries', (
                  select json_agg(json_build_object(
                    'id', e."ID", 'label', e."LABEL", 'assignmentIndex', e."ASSIGNMENT_INDEX", #${slot("e")},
                    'room', #${roomLabel("r")},
                    'entryTypes', #${entryTypes("e")},
                    'annotations', (
                      select count(*) from "ANNOTATIONS" a
                      where a."REPORT_CARD_ENTRY" = e."ID" and a."INVALIDATED" is null
                    ),
                    'reschedules', (
                      select coalesce(json_agg(json_build_object(
                        'id', m."ID", #${slot("m")}, 'room', #${roomLabel("mr")}, 'reason', m."REASON",
                        'lastModified', #${lastModified("m")}
                      ) order by m."LAST_MODIFIED"), '[]')
                      from "REPORT_CARD_RESCHEDULED" m join "ROOMS" mr on mr."ID" = m."ROOM"
                      where m."REPORT_CARD_ENTRY" = e."ID" and m."INVALIDATED" is null
                    )
                  ) order by e."ASSIGNMENT_INDEX")
                  from "REPORT_CARD_ENTRY" e join "ROOMS" r on r."ID" = e."ROOM"
                  where e."STUDENT" = st."ID" and e."LABWORK" = l."ID" and e."INVALIDATED" is null
                )
              ) order by s."START" desc, l."LABEL")
            ) as course
            from "LABWORK" l
            join "COURSES" c on c."ID" = l."COURSE"
            join "SEMESTERS" s on s."ID" = l."SEMESTER"
            where l."ID" in (
                select e."LABWORK" from "REPORT_CARD_ENTRY" e
                where e."STUDENT" = st."ID" and e."INVALIDATED" is null
              )
              and l."INVALIDATED" is null
              and (viewer.is_admin or (
                l."COURSE" = any(viewer.courses)
                and (viewer."STATUS" in ('employee', 'lecturer') or l."SEMESTER" = viewer."SEMESTER")
              ))
            group by c."ID"
          ) x
        )
      )
      from viewer
      join "USERS" st on st."ID" = $student and st."INVALIDATED" is null
      where viewer.is_admin or cardinality(viewer.courses) > 0
    """.as[RawJson].headOption)
      .map(_.getOrElse(throw new NoSuchElementException(s"no student $student, no current semester or no permission")))
  }
}
