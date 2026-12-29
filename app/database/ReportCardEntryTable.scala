package database

import java.sql.Date
import java.sql.Time
import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._

class ReportCardEntryTable(tag: Tag)
    extends Table[ReportCardEntryDb](tag, "REPORT_CARD_ENTRY")
    with UniqueTable
    with LabworkIdTable
    with LabelTable
    with DateStartEndTable
    with RoomIdTable
    with UserIdTable {
  protected override def userColumnName: String = "STUDENT"

  def assignmentIndex = column[Int]("ASSIGNMENT_INDEX")

  override def * =
    (user, labwork, label, date, start, end, room, assignmentIndex, lastModified, id).mapTo[ReportCardEntryDb]
}

case class ReportCardEntryDb(
    student: UUID,
    labwork: UUID,
    label: String,
    date: Date,
    start: Time,
    end: Time,
    room: UUID,
    assignmentIndex: Int = -1,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    id: UUID = UUID.randomUUID
)
