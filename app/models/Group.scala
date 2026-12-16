package models

import java.util.UUID

import play.api.libs.json._

case class Group(label: String, labwork: UUID, members: Set[UUID], id: UUID = UUID.randomUUID) extends UniqueEntity

object Group {
  implicit val writes: Writes[Group] = Json.writes[Group]
}
