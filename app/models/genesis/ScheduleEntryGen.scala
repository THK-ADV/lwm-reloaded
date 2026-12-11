package models.genesis

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import models.Group
import play.api.libs.functional.syntax._
import play.api.libs.json.JsPath
import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import utils.date.DateTimeJsonFormatter._
import utils.Ops.JsPathX

case class ScheduleEntryGen(
    start: LocalTime,
    end: LocalTime,
    date: LocalDate,
    room: UUID,
    supervisor: Set[UUID],
    group: Group
)

object ScheduleEntryGen {

  implicit val writes: Writes[ScheduleEntryGen] =
    (JsPath \ "start")
      .write[LocalTime]
      .and((JsPath \ "end").write[LocalTime])
      .and((JsPath \ "date").write[LocalDate])
      .and((JsPath \ "room").write[UUID])
      .and((JsPath \ "supervisor").writeSet[UUID])
      .and((JsPath \ "group").write[Group](using Group.writes))(Tuple.fromProductTyped[ScheduleEntryGen])

  implicit val reads: Reads[ScheduleEntryGen] = Json.reads[ScheduleEntryGen]
}
