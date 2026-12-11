package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.ReportCardEvaluation
import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter
import utils.date.DateTimeOps.SqlTimestampConverter

class ReportCardEvaluationTable(tag: Tag)
    extends Table[ReportCardEvaluationDb](tag, "REPORT_CARD_EVALUATION")
    with UniqueTable
    with UserIdTable
    with LabworkIdTable
    with LabelTable
    with EntryTypeLikeTable {
  protected override def userColumnName: String = "STUDENT"

  override def * = (user, labwork, label, bool, int, lastModified, invalidated, id).mapTo[ReportCardEvaluationDb]
}

case class ReportCardEvaluationDb(
    student: UUID,
    labwork: UUID,
    label: String,
    bool: Boolean,
    int: Int,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    invalidated: Option[Timestamp] = None,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity {
  override def toUniqueEntity: ReportCardEvaluation =
    ReportCardEvaluation(student, labwork, label, bool, int, lastModified.dateTime, id)
}
