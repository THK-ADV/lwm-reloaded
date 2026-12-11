package models

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import play.api.libs.functional.syntax._
import play.api.libs.json._
import utils.date.DateTimeJsonFormatter._
import utils.Ops.JsPathX

sealed trait ScheduleEntryLike extends UniqueEntity {
  def labworkId: UUID
  def start: LocalTime
  def end: LocalTime
  def date: LocalDate
  def groupId: UUID
  def roomId: UUID
}

case class ScheduleEntry(
    labwork: UUID,
    start: LocalTime,
    end: LocalTime,
    date: LocalDate,
    room: UUID,
    supervisor: Set[UUID],
    group: UUID,
    id: UUID = UUID.randomUUID
) extends ScheduleEntryLike {
  override def labworkId = labwork

  override def groupId = group

  override def roomId = room
}

case class ScheduleEntryAtom(
    labwork: LabworkAtom,
    start: LocalTime,
    end: LocalTime,
    date: LocalDate,
    room: Room,
    supervisor: Set[User],
    group: Group,
    id: UUID
) extends ScheduleEntryLike {
  override def labworkId = labwork.id

  override def groupId = group.id

  override def roomId = room.id
}

case class ScheduleEntryProtocol(
    labwork: UUID,
    start: LocalTime,
    end: LocalTime,
    date: LocalDate,
    room: UUID,
    supervisor: Set[UUID],
    group: UUID
)

object ScheduleEntry {
  implicit val writes: Writes[ScheduleEntry] = Json.writes[ScheduleEntry]
  implicit val reads: Reads[ScheduleEntry]   = Json.reads[ScheduleEntry]
}

object ScheduleEntryProtocol {
  implicit val reads: Reads[ScheduleEntryProtocol]   = Json.reads[ScheduleEntryProtocol]
  implicit val writes: Writes[ScheduleEntryProtocol] = Json.writes[ScheduleEntryProtocol]
}

object ScheduleEntryAtom {

  implicit val writes: Writes[ScheduleEntryAtom] =
    (JsPath \ "labwork")
      .write[LabworkAtom](using LabworkAtom.writes)
      .and((JsPath \ "start").write[LocalTime])
      .and((JsPath \ "end").write[LocalTime])
      .and((JsPath \ "date").write[LocalDate])
      .and((JsPath \ "room").write[Room](using Room.writes))
      .and((JsPath \ "supervisor").writeSet[User])
      .and((JsPath \ "group").write[Group](using Group.writes))
      .and((JsPath \ "id").write[UUID])(Tuple.fromProductTyped[ScheduleEntryAtom])
}

object ScheduleEntryLike {

  implicit val writes: Writes[ScheduleEntryLike] = {
    case scheduleEntry: ScheduleEntry         => Json.toJson(scheduleEntry)(using ScheduleEntry.writes)
    case scheduleEntryAtom: ScheduleEntryAtom => Json.toJson(scheduleEntryAtom)(using ScheduleEntryAtom.writes)
  }
}
