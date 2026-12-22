package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

class ReportCardEvaluationTable(tag: Tag)
    extends Table[ReportCardEvaluationDb](tag, "REPORT_CARD_EVALUATION")
    with UserIdTable
    with LabworkIdTable {
  protected override def userColumnName: String = "STUDENT"

  def passed = column[Boolean]("PASSED")

  def explicit = column[Boolean]("EXPLICIT")

  def lastModified = column[Timestamp]("LAST_MODIFIED")

  override def * = (user, labwork, passed, explicit, lastModified).mapTo[ReportCardEvaluationDb]
}

/** Whether a student passed a labwork, either by its rules or because someone decided it explicitly. */
case class ReportCardEvaluationDb(
    student: UUID,
    labwork: UUID,
    passed: Boolean,
    explicit: Boolean = false,
    lastModified: Timestamp = LocalDateTime.now.timestamp
)
