package models

import java.util.UUID

import database.helper.UserStatus
import play.api.libs.functional.syntax._
import play.api.libs.json.JsPath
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
) extends User {
  override def status = UserStatus.StudentStatus
}

case class StudentAtom(
    campusId: String,
    lastname: String,
    firstname: String,
    email: String,
    registrationId: String,
    enrollment: Degree,
    id: UUID
) extends User {
  override def status = UserStatus.StudentStatus
}

object Student {
  implicit val writes: Writes[Student] = Json.writes[Student]
}

object StudentAtom {

  implicit val writes: Writes[StudentAtom] =
    (JsPath \ "campusId")
      .write[String]
      .and((JsPath \ "lastname").write[String])
      .and((JsPath \ "firstname").write[String])
      .and((JsPath \ "email").write[String])
      .and((JsPath \ "registrationId").write[String])
      .and((JsPath \ "enrollment").write[Degree](using Degree.writes))
      .and((JsPath \ "id").write[UUID])(Tuple.fromProductTyped[StudentAtom])
}
