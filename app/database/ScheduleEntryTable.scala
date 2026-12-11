package database

import java.sql.Date
import java.sql.Time
import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.ScheduleEntry
import models.UniqueDbEntity
import models.UniqueEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._

class ScheduleEntryTable(tag: Tag)
    extends Table[ScheduleEntryDb](tag, "SCHEDULE_ENTRY")
    with UniqueTable
    with LabworkIdTable
    with RoomIdTable
    with GroupIdTable
    with DateStartEndTable {

  override def * = (labwork, start, end, date, room, group, lastModified, invalidated, id) <> (mapRow, unmapRow)

  def mapRow: ((UUID, Time, Time, Date, UUID, UUID, Timestamp, Option[Timestamp], UUID)) => ScheduleEntryDb = {
    case (labwork, start, end, date, room, group, lastModified, invalidated, id) =>
      ScheduleEntryDb(labwork, start, end, date, room, Set.empty, group, lastModified, invalidated, id)
  }

  def unmapRow: ScheduleEntryDb => Option[(UUID, Time, Time, Date, UUID, UUID, Timestamp, Option[Timestamp], UUID)] = {
    entry =>
      Option(
        (
          entry.labwork,
          entry.start,
          entry.end,
          entry.date,
          entry.room,
          entry.group,
          entry.lastModified,
          entry.invalidated,
          entry.id
        )
      )
  }

  def containsSupervisor(supervisor: UUID) =
    TableQuery[ScheduleEntrySupervisorTable].filter(e => e.scheduleEntry === id && e.user === supervisor).exists
}

class ScheduleEntrySupervisorTable(tag: Tag)
    extends Table[ScheduleEntrySupervisor](tag, "SCHEDULE_ENTRY_SUPERVISOR")
    with UniqueTable
    with UserIdTable {
  protected override def userColumnName: String = "SUPERVISOR"

  def scheduleEntry = column[UUID]("SCHEDULE_ENTRY")

  def scheduleEntryFk = foreignKey("SCHEDULE_ENTRIES_fkey", scheduleEntry, TableQuery[ScheduleEntryTable])(_.id)

  override def * = (scheduleEntry, user, id).mapTo[ScheduleEntrySupervisor]
}

case class ScheduleEntryDb(
    labwork: UUID,
    start: Time,
    end: Time,
    date: Date,
    room: UUID,
    supervisor: Set[UUID],
    group: UUID,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    invalidated: Option[Timestamp] = None,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity {
  override def toUniqueEntity: ScheduleEntry =
    ScheduleEntry(labwork, start.localTime, end.localTime, date.localDate, room, supervisor, group, id)

  override def equals(that: scala.Any) =
    that match {
      case ScheduleEntryDb(l, s, e, d, r, sup, g, _, _, i) =>
        l == labwork &&
        s.localTime == start.localTime &&
        e.localTime == end.localTime &&
        d.localDate.isEqual(date.localDate) &&
        r == room &&
        sup == supervisor &&
        g == group &&
        i == id
      case _ => false
    }
}

case class ScheduleEntrySupervisor(scheduleEntry: UUID, supervisor: UUID, id: UUID = UUID.randomUUID)
    extends UniqueEntity
