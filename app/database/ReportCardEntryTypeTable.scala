package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

class ReportCardEntryTypeTable(tag: Tag)
    extends Table[ReportCardEntryTypeDb](tag, "REPORT_CARD_ENTRY_TYPE")
    with UniqueTable
    with EntryTypeTable {
  def bool = column[Option[Boolean]]("BOOL")

  def int = column[Int]("INT")

  def reportCardEntry = column[UUID]("REPORT_CARD_ENTRY")

  override def * = (reportCardEntry, entryType, bool, int, lastModified, id).mapTo[ReportCardEntryTypeDb]
}

case class ReportCardEntryTypeDb(
    reportCardEntry: UUID,
    entryType: String,
    bool: Option[Boolean] = None,
    int: Int = 0,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    id: UUID = UUID.randomUUID
)
