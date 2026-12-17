package controllers.serviceResource

import java.util.UUID

import play.api.libs.json.Json
import play.api.libs.json.Reads

case class GroupChangeRequest(labwork: UUID, student: UUID, group: UUID)

object GroupChangeRequest {
  implicit val reads: Reads[GroupChangeRequest] = Json.reads[GroupChangeRequest]
}
