package database

import java.sql.Date
import java.sql.Time
import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.ReportCardRescheduled
import models.UniqueDbEntity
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
    (reportCardEntry, date, start, end, room, reason, lastModified, invalidated, id).mapTo[ReportCardRescheduledDb]
}

case class ReportCardRescheduledDb(
    reportCardEntry: UUID,
    date: Date,
    start: Time,
    end: Time,
    room: UUID,
    reason: Option[String] = None,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    invalidated: Option[Timestamp] = None,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity {
  override def toUniqueEntity: ReportCardRescheduled =
    ReportCardRescheduled(
      date.localDate,
      start.localTime,
      end.localTime,
      room,
      reason,
      lastModified.dateTime,
      id
    )

  override def equals(that: scala.Any) =
    that match {
      case ReportCardRescheduledDb(rc, dt, st, et, r, rs, _, _, i) =>
        rc == reportCardEntry &&
        dt.localDate == date.localDate &&
        st.localTime == start.localTime &&
        et.localTime == end.localTime &&
        r == room &&
        rs == reason &&
        i == id
      case _ => false
    }
}
