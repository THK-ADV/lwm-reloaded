package models

import java.util.UUID

import play.api.libs.json._

case class Authority(user: UUID, role: UUID, course: Option[UUID] = None, id: UUID = UUID.randomUUID)
    extends UniqueEntity

case class AuthorityProtocol(user: UUID, role: UUID)

object Authority {
  implicit val writes: Writes[Authority] = Json.writes[Authority]
}

object AuthorityProtocol {
  implicit val reads: Reads[AuthorityProtocol] = Json.reads[AuthorityProtocol]
}
