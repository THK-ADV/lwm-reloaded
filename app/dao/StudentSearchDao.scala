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
   * Non-admins also need a visible card or application to see the student's personal data.
   */
  def reportCards(user: UUID, student: UUID): Future[RawJson]
}

final class StudentSearchDaoImpl @Inject() (db: Database, private implicit val executionContext: ExecutionContext)
    extends StudentSearchDao {

  import JsonSql._

  override def reportCards(user: UUID, student: UUID): Future[RawJson] = {
    val today = Date.valueOf(LocalDate.now)

    db.run(sql"""
      with viewer as materialized (
        select u."STATUS", s."ID" as "SEMESTER",
          exists (
            select from #${AuthorityDao.validGrants}
            where a."USER" = u."ID" and r."LABEL" = ${Admin.label}
          ) as is_admin,
          array(
            select a."COURSE" from #${AuthorityDao.validGrants}
            where a."USER" = u."ID" and a."COURSE" is not null
          ) as courses
        from "USERS" u cross join "SEMESTERS" s
        where u."ID" = $user and u."INVALIDATED" is null
          and $today between s."START" and s."END" and s."INVALIDATED" is null
        limit 1
      ), visible_labworks as materialized (
        select l."ID", l."COURSE", l."SEMESTER", l."LABEL" from "LABWORK" l cross join viewer
        where l."INVALIDATED" is null
          and (viewer.is_admin or (
            l."COURSE" = any(viewer.courses)
            and (viewer."STATUS" in #${UserDao.staffStatuses} or l."SEMESTER" = viewer."SEMESTER")
          ))
      ), card_labworks as materialized (
        select * from visible_labworks where "ID" in (
          select "LABWORK" from "REPORT_CARD_ENTRY" where "STUDENT" = $student and "INVALIDATED" is null
        )
      )
      select json_build_object(
        'user', json_build_object('id', st."ID", 'campusId', coalesce(st."CAMPUS_ID", '???'), 'lastname', st."LASTNAME",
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
            from card_labworks l
            join "COURSES" c on c."ID" = l."COURSE"
            join "SEMESTERS" s on s."ID" = l."SEMESTER"
            group by c."ID"
          ) x
        )
      )
      from viewer
      join "USERS" st on st."ID" = $student and st."INVALIDATED" is null
      where viewer.is_admin or exists (select from card_labworks) or exists (
        select from "LABWORKAPPLICATIONS" a join visible_labworks l on l."ID" = a."LABWORK"
        where a."APPLICANT" = st."ID" and a."INVALIDATED" is null
      )
    """.as[RawJson].headOption)
      .map(_.getOrElse(throw new NoSuchElementException(s"no student $student, no current semester or no permission")))
  }
}
