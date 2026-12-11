package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.helper.EvaluationProperty
import models.ReportCardEvaluationPattern
import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

class ReportCardEvaluationPatternTable(tag: Tag)
    extends Table[ReportCardEvaluationPatternDb](tag, "REPORT_CARD_EVALUATION_PATTERN")
    with UniqueTable
    with LabworkIdTable
    with EntryTypeTable {
  def min = column[Int]("MIN")

  def property = column[String]("property")

  override def * =
    (labwork, entryType, min, property, lastModified, invalidated, id).mapTo[ReportCardEvaluationPatternDb]
}

case class ReportCardEvaluationPatternDb(
    labwork: UUID,
    entryType: String,
    min: Int,
    property: String,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    invalidated: Option[Timestamp] = None,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity {
  override def toUniqueEntity: ReportCardEvaluationPattern =
    ReportCardEvaluationPattern(labwork, entryType, min, EvaluationProperty(property), id)
}
