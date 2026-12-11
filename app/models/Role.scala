package models

import java.util.UUID

import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes

case class Role(label: String, id: UUID = UUID.randomUUID) extends UniqueEntity

object Role {
  implicit val writes: Writes[Role] = Json.writes[Role]
  implicit val reads: Reads[Role]   = Json.reads[Role]
}
