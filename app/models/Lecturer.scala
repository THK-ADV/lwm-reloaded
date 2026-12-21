package models

import java.util.UUID

import database.helper.UserStatus
import play.api.libs.json.Json
import play.api.libs.json.Writes

case class Lecturer(
    campusId: String,
    lastname: String,
    firstname: String,
    email: String,
    id: UUID = UUID.randomUUID
) extends User {
  override def status = UserStatus.LecturerStatus
}

object Lecturer {
  implicit val writes: Writes[Lecturer] = Json.writes[Lecturer]
}
