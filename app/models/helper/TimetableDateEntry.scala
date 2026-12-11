package models.helper

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

case class TimetableDateEntry(
    weekday: Weekday,
    date: LocalDate,
    start: LocalTime,
    end: LocalTime,
    room: UUID,
    supervisor: Set[UUID]
)
