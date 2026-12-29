package models

import java.util.UUID

import play.api.libs.json._

case class LabworkProtocol(
    label: String,
    description: String,
    semester: UUID,
    course: UUID,
    degree: UUID,
    subscribable: Boolean,
    published: Boolean
)

object LabworkProtocol {
  implicit val reads: Reads[LabworkProtocol] = Json.reads[LabworkProtocol]
}
