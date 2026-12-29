package models

import java.util.UUID

import play.api.libs.json._

case class LabworkApplicationProtocol(labwork: UUID, applicant: UUID, friends: Set[UUID])

object LabworkApplicationProtocol {
  implicit val reads: Reads[LabworkApplicationProtocol] = Json.reads[LabworkApplicationProtocol]
}
