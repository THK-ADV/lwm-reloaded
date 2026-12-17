package models

import java.util.UUID

import play.api.libs.json._

case class Labwork(
    label: String,
    description: String,
    semester: UUID,
    course: UUID,
    degree: UUID,
    subscribable: Boolean = false,
    published: Boolean = false,
    id: UUID = UUID.randomUUID
) extends UniqueEntity

case class LabworkProtocol(
    label: String,
    description: String,
    semester: UUID,
    course: UUID,
    degree: UUID,
    subscribable: Boolean,
    published: Boolean
)

object Labwork {
  implicit val writes: Writes[Labwork] = Json.writes[Labwork]
}

object LabworkProtocol {
  implicit val reads: Reads[LabworkProtocol] = Json.reads[LabworkProtocol]
}
