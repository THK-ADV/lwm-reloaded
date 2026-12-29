package models

import java.util.UUID

import play.api.libs.json.Json
import play.api.libs.json.Writes

case class Student(
    campusId: String,
    lastname: String,
    firstname: String,
    email: String,
    registrationId: String,
    enrollment: UUID,
    id: UUID = UUID.randomUUID
) extends User

case class StudentAtom(
    campusId: String,
    lastname: String,
    firstname: String,
    email: String,
    registrationId: String,
    enrollment: Degree,
    id: UUID
) extends User

object Student {
  implicit val writes: Writes[Student] = Json.writes[Student]
}

object StudentAtom {
  implicit val writes: Writes[StudentAtom] = Json.writes[StudentAtom]
}
