package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.AnnotationLike.Annotation
import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter
import utils.date.DateTimeOps.SqlTimestampConverter

class AnnotationTable(tag: Tag)
    extends Table[AnnotationDb](tag, "ANNOTATIONS")
    with UniqueTable
    with UserIdTable
    with ReportCardEntryIdTable {

  def message = column[String]("MESSAGE")

  protected override def userColumnName: String = "AUTHOR"

  override def * = (reportCardEntry, user, message, lastModified, invalidated, id).mapTo[AnnotationDb]
}

case class AnnotationDb(
    reportCardEntry: UUID,
    author: UUID,
    message: String,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    invalidated: Option[Timestamp] = None,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity {
  override def toUniqueEntity: Annotation = Annotation(reportCardEntry, author, message, lastModified.dateTime, id)
}
