package models

import java.time.LocalDateTime
import java.util.UUID

import play.api.libs.json._

case class LabworkApplication(
    labwork: UUID,
    applicant: UUID,
    friends: Set[UUID],
    lastModified: LocalDateTime,
    id: UUID = UUID.randomUUID
) extends UniqueEntity {

  override def equals(obj: Any) =
    obj match {
      case LabworkApplication(l, a, f, _, i) =>
        l == labwork &&
        a == applicant &&
        f == friends &&
        i == id
      case _ => false
    }
}

case class LabworkApplicationProtocol(labwork: UUID, applicant: UUID, friends: Set[UUID])

object LabworkApplicationProtocol {
  implicit val reads: Reads[LabworkApplicationProtocol] = Json.reads[LabworkApplicationProtocol]
}
