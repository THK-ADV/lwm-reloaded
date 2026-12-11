package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.Degree
import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

class DegreeTable(tag: Tag)
    extends Table[DegreeDb](tag, "DEGREES")
    with UniqueTable
    with LabelTable
    with AbbreviationTable {
  override def * = (label, abbreviation, lastModified, invalidated, id).mapTo[DegreeDb]
}

case class DegreeDb(
    label: String,
    abbreviation: String,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    invalidated: Option[Timestamp] = None,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity {
  override def toUniqueEntity: Degree = Degree(label, abbreviation, id)
}
