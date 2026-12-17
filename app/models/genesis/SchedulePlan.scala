package models.genesis

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import play.api.libs.json.Json
import play.api.libs.json.OFormat
import play.api.libs.json.OWrites
import utils.date.DateTimeJsonFormatter._

case class PlannedGroup(label: String, members: Set[UUID], id: UUID = UUID.randomUUID)

case class PlannedEntry(
    date: LocalDate,
    start: LocalTime,
    end: LocalTime,
    room: UUID,
    supervisor: Set[UUID],
    group: UUID
)

/** Groups and appointments of a labwork. The preview returns it and creating the schedule takes it back unchanged. */
case class SchedulePlan(labwork: UUID, groups: Vector[PlannedGroup], entries: Vector[PlannedEntry])

/** Members of a group who attend an appointment of another labwork at the same time. */
case class Conflict(date: LocalDate, start: LocalTime, end: LocalTime, group: String, members: Vector[UUID])

/** `fitness` is the number of generations it took to find the plan. */
case class SchedulePreview(plan: SchedulePlan, conflicts: Vector[Conflict], fitness: Int)

/** An appointment of another labwork with the members of its group. */
case class RivalEntry(date: LocalDate, start: LocalTime, end: LocalTime, members: Set[UUID])

object SchedulePlan {
  private implicit val groupFormat: OFormat[PlannedGroup] = Json.format[PlannedGroup]
  private implicit val entryFormat: OFormat[PlannedEntry] = Json.format[PlannedEntry]

  implicit val format: OFormat[SchedulePlan] = Json.format[SchedulePlan]
}

object SchedulePreview {
  private implicit val conflictWrites: OWrites[Conflict] = Json.writes[Conflict]

  implicit val writes: OWrites[SchedulePreview] = Json.writes[SchedulePreview]
}
