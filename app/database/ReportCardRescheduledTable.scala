package database

import java.sql.Date
import java.sql.Time
import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._

class ReportCardRescheduledTable(tag: Tag)
    extends Table[ReportCardRescheduledDb](tag, "REPORT_CARD_RESCHEDULED")
    with UniqueTable
    with DateStartEndTable
    with RoomIdTable
    with ReportCardEntryIdTable {
  def reason = column[Option[String]]("REASON")

  override def * =
    (reportCardEntry, date, start, end, room, reason, lastModified, id).mapTo[ReportCardRescheduledDb]
}

case class ReportCardRescheduledDb(
    reportCardEntry: UUID,
    date: Date,
    start: Time,
    end: Time,
    room: UUID,
    reason: Option[String] = None,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    id: UUID = UUID.randomUUID
)
