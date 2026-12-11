package models.genesis

import java.util.UUID

import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes

case class ScheduleGen(labwork: UUID, entries: Vector[ScheduleEntryGen])

object ScheduleGen {
  implicit val writes: Writes[ScheduleGen] = Json.writes[ScheduleGen]

  implicit val reads: Reads[ScheduleGen] = Json.reads[ScheduleGen]
}
