package dao

import java.util.UUID

import scala.concurrent.ExecutionContext

import dao.helper.JsonSql._
import dao.helper.NoEntityFound
import database.helper.UserStatus.StudentStatus
import database.LwmPostgresProfile.api._
import slick.jdbc.GetResult
import slick.jdbc.SQLActionBuilder
import utils.Ops.ensure

/** What sheets and mails say about a labwork. */
case class LabworkHeader(label: String, semester: String, course: String, lecturer: String, degree: String)

/** Ties the labwork of a request to the course the user is authorized for. */
object LabworkScope {

  private implicit val getHeader: GetResult[LabworkHeader] = GetResult(
    using r => LabworkHeader(r.<<, r.<<, r.<<, r.<<, r.<<)
  )

  /** Fails unless the labwork belongs to the course. */
  def check(course: UUID, labwork: UUID)(implicit ctx: ExecutionContext): DBIO[Unit] = check(course, Set(labwork))

  /** Fails unless all labworks belong to the course. */
  def check(course: UUID, labworks: Set[UUID])(implicit ctx: ExecutionContext): DBIO[Unit] =
    all(labworks, sql"""select "ID" from "LABWORK" where "ID" = any(${labworks.toSeq}) and "COURSE" = $course""")

  /**
   * Like `check`, and holds a lock until the transaction ends, so changes to the applications, groups and schedule of a
   * labwork run one after another. Students apply without a course, which needs an open registration.
   */
  def lock(labwork: UUID, course: Option[UUID])(implicit ctx: ExecutionContext): DBIO[Unit] =
    one(sql"""
      select "SUBSCRIBABLE" and not "PUBLISHED" from "LABWORK"
      where "ID" = $labwork and "COURSE" = coalesce($course, "COURSE")
      for no key update
    """.as[Boolean]).flatMap(open => ensure(course.isDefined || open, "registration for this labwork is closed"))

  def lock(course: UUID, labwork: UUID)(implicit ctx: ExecutionContext): DBIO[Unit] = lock(labwork, Some(course))

  /** Locks several labworks of a course, always in the same order to avoid deadlocks. */
  def lock(course: UUID, labworks: Set[UUID])(implicit ctx: ExecutionContext): DBIO[Unit] =
    all(
      labworks,
      sql"""select "ID" from "LABWORK" where "ID" = any(${labworks.toSeq}) and "COURSE" = $course
            order by "ID" for no key update"""
    )

  def ensureUnevaluated(labwork: UUID, student: Option[UUID])(implicit ctx: ExecutionContext): DBIO[Unit] =
    sql"""select exists (select from "REPORT_CARD_EVALUATION"
      where "LABWORK" = $labwork and ($student::uuid is null or "STUDENT" = $student))"""
      .as[Boolean]
      .head
      .flatMap(found => ensure(!found, "Löschen nicht möglich. Es liegen bereits Prüfungsergebnisse vor."))

  /** A student can only submit or revise an application for their degree, with partners from that degree. */
  def lockRegistration(labwork: UUID, students: Set[UUID])(implicit ctx: ExecutionContext): DBIO[Unit] =
    one(sql"""
      select l."SUBSCRIBABLE" and not l."PUBLISHED", (
        select count(*) from "USERS" u
        where u."ID" = any(${students.toSeq}) and u."ENROLLMENT" = l."DEGREE"
          and u."STATUS" = ${StudentStatus.label} and u."DISABLED_AT" is null
          and u."CAMPUS_ID" not in ('', '???')
      ) = ${students.size}
      from "LABWORK" l where l."ID" = $labwork
      for no key update
    """.as[(Boolean, Boolean)]).flatMap {
      case (open, eligible) =>
        ensure(open, "registration for this labwork is closed") >> ensure(eligible, "invalid applicant or partner")
    }

  def header(course: UUID, labwork: UUID)(implicit ctx: ExecutionContext): DBIO[LabworkHeader] =
    one(sql"""
      select l."LABEL", s."ABBREVIATION", c."LABEL", u."FIRSTNAME" || ' ' || u."LASTNAME", d."LABEL"
      from "LABWORK" l
      join "SEMESTERS" s on s."ID" = l."SEMESTER"
      join "COURSES" c on c."ID" = l."COURSE"
      join "USERS" u on u."ID" = c."LECTURER"
      join "DEGREES" d on d."ID" = l."DEGREE"
      where l."ID" = $labwork and l."COURSE" = $course
    """.as[LabworkHeader])

  private def one[A](query: DBIO[Vector[A]])(implicit ctx: ExecutionContext): DBIO[A] =
    query.flatMap(_.headOption.fold[DBIO[A]](DBIO.failed(NoEntityFound))(DBIO.successful))

  private def all(labworks: Set[UUID], query: SQLActionBuilder)(implicit ctx: ExecutionContext): DBIO[Unit] =
    query.as[UUID].flatMap(found => if (found.size == labworks.size) DBIO.unit else DBIO.failed(NoEntityFound))
}
