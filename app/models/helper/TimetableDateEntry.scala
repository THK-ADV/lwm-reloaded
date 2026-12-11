package models.helper

import java.time.{LocalDate, LocalTime}
import java.util.UUID


case class TimetableDateEntry(weekday: Weekday, date: LocalDate, start: LocalTime, end: LocalTime, room: UUID, supervisor: Set[UUID])
