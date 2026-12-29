package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql
import models.RawJson
import security.CurrentUser
import security.LWMRole.Admin
import slick.jdbc.PostgresProfile.api.Database

trait StudentSearchDao {

  /**
   * The report cards of a student, as far as the searching user may see them:
   *   - admins see all of them
   *   - employees and lecturers see those of courses they have an authority for
   *   - students (assistants) see those of courses they have an authority for in the current semester
   *
   * Non-admins also need a visible card or application to see the student's personal data.
   */
  def reportCards(user: CurrentUser, student: UUID): Future[RawJson]
}

final class StudentSearchDaoImpl @Inject() (db: Database, private implicit val executionContext: ExecutionContext)
    extends StudentSearchDao {

  import JsonSql._

  override def reportCards(user: CurrentUser, student: UUID): Future[RawJson] = {
    import database.LwmPostgresProfile.api._
    val isAdmin = user.isAuthorized(None, List(Admin))

    db.run(sql"""
      with current as (
        select "ID" from "SEMESTERS" where current_date between "START" and "END" limit 1
      ), visible_labworks as (
        select l."ID", l."COURSE", l."SEMESTER", l."LABEL" from "LABWORK" l cross join current
        where $isAdmin or (l."COURSE" = any(${user.courses}) and (${user.isStaff} or l."SEMESTER" = current."ID"))
      ), card_labworks as (
        select * from visible_labworks where "ID" in (
          select "LABWORK" from "REPORT_CARD_ENTRY" where "STUDENT" = $student
        )
      )
      select json_build_object(
        'user', json_build_object('id', st."ID", 'campusId', coalesce(st."CAMPUS_ID", '???'), 'lastname', st."LASTNAME",
          'firstname', st."FIRSTNAME", 'email', st."EMAIL",
          'enrollment', (select d."LABEL" from "DEGREES" d where d."ID" = st."ENROLLMENT")),
        'semester', current."ID",
        'courses', (
          select coalesce(json_agg(x.course order by x.is_current desc, x."ABBREVIATION"), '[]') from (
            select c."ABBREVIATION", bool_or(l."SEMESTER" = current."ID") as is_current, json_build_object(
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
                      where a."REPORT_CARD_ENTRY" = e."ID"
                    ),
                    'reschedules', #${ReportCardRescheduledDao.moves("e")}
                  ) order by e."ASSIGNMENT_INDEX")
                  from "REPORT_CARD_ENTRY" e join "ROOMS" r on r."ID" = e."ROOM"
                  where e."STUDENT" = st."ID" and e."LABWORK" = l."ID"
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
      from current
      join "USERS" st on st."ID" = $student and st."DISABLED_AT" is null
      where $isAdmin or exists (select from card_labworks) or exists (
        select from "LABWORKAPPLICATIONS" a join visible_labworks l on l."ID" = a."LABWORK"
        where a."APPLICANT" = st."ID"
      )
    """.as[RawJson].headOption)
      .map(_.getOrElse(throw new NoSuchElementException(s"no student $student, no current semester or no permission")))
  }
}
