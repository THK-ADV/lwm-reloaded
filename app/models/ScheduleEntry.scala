package models

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

case class ScheduleEntry(
    labwork: UUID,
    start: LocalTime,
    end: LocalTime,
    date: LocalDate,
    room: UUID,
    supervisor: Set[UUID],
    group: UUID,
    id: UUID = UUID.randomUUID
) extends UniqueEntity
