package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.Future

import dao.helper.JsonSql._
import database.LwmPostgresProfile.api._

trait ReportCardEntryTypeDao {

  /** Returns the number of updated rows: 0 if the entry type is of another course or on the grader's own card. */
  def updateFields(course: UUID, id: UUID, grader: UUID, bool: Option[Boolean], int: Int): Future[Int]

  /** Sets the given values on the cards the students have for the assignment. Returns the number of updated rows. */
  def updateMany(
      course: UUID,
      labwork: UUID,
      students: List[UUID],
      assignmentEntry: UUID,
      entryType: String,
      bool: Option[Boolean],
      int: Option[Int]
  ): Future[Int]
}

final class ReportCardEntryTypeDaoImpl @Inject() (db: Database) extends ReportCardEntryTypeDao {

  def updateFields(course: UUID, id: UUID, grader: UUID, bool: Option[Boolean], int: Int): Future[Int] =
    db.run(sqlu"""
      update "REPORT_CARD_ENTRY_TYPE" t set "BOOL" = $bool, "INT" = $int, "LAST_MODIFIED" = localtimestamp
      from "REPORT_CARD_ENTRY" r join "LABWORK" l on l."ID" = r."LABWORK"
      where r."ID" = t."REPORT_CARD_ENTRY" and t."ID" = $id and l."COURSE" = $course
        and r."STUDENT" <> $grader
    """)

  def updateMany(
      course: UUID,
      labwork: UUID,
      students: List[UUID],
      assignmentEntry: UUID,
      entryType: String,
      bool: Option[Boolean],
      int: Option[Int]
  ): Future[Int] =
    db.run(sqlu"""
      update "REPORT_CARD_ENTRY_TYPE" t
      set "BOOL" = coalesce($bool, t."BOOL"), "INT" = coalesce($int, t."INT"), "LAST_MODIFIED" = localtimestamp
      from "REPORT_CARD_ENTRY" r
      join "LABWORK" l on l."ID" = r."LABWORK"
      join "ASSIGNMENT_ENTRY" a
        on (a."LABWORK", a."LABEL", a."INDEX") = (r."LABWORK", r."LABEL", r."ASSIGNMENT_INDEX")
      where r."ID" = t."REPORT_CARD_ENTRY" and t."ENTRY_TYPE" = $entryType
        and r."LABWORK" = $labwork and r."STUDENT" = any($students)
        and l."COURSE" = $course and a."ID" = $assignmentEntry
    """)
}
