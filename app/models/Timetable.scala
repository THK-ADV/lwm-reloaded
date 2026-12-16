package models

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import play.api.libs.json._
import utils.date.DateTimeJsonFormatter._

case class Timetable(
    labwork: UUID,
    entries: Set[TimetableEntry],
    start: LocalDate,
    localBlacklist: Set[UUID],
    id: UUID = UUID.randomUUID
) extends UniqueEntity

case class TimetableProtocol(labwork: UUID, entries: Set[TimetableEntry], start: LocalDate, localBlacklist: Set[UUID])

case class TimetableEntry(supervisor: Set[UUID], room: UUID, dayIndex: Int, start: LocalTime, end: LocalTime)

object Timetable {
  implicit val writes: Writes[Timetable] = Json.writes[Timetable]
}

object TimetableProtocol {
  implicit val reads: Reads[TimetableProtocol] = Json.reads[TimetableProtocol]
}

object TimetableEntry {
  implicit val reads: Reads[TimetableEntry] = Json.reads[TimetableEntry]

  implicit val writes: Writes[TimetableEntry] = Json.writes[TimetableEntry]
}
