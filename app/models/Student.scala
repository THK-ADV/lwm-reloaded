package models

import java.util.UUID

import database.helper.LdapUserStatus
import play.api.libs.functional.syntax._
import play.api.libs.json.JsPath
import play.api.libs.json.Json
import play.api.libs.json.Writes

trait StudentLike extends User {
  def registrationId: String

  def enrollmentId: UUID
}

case class Student(
    systemId: String,
    campusId: String,
    lastname: String,
    firstname: String,
    email: String,
    registrationId: String,
    enrollment: UUID,
    id: UUID = UUID.randomUUID
) extends StudentLike {
  override def enrollmentId = enrollment

  override def status = LdapUserStatus.StudentStatus
}

case class StudentAtom(
    systemId: String,
    campusId: String,
    lastname: String,
    firstname: String,
    email: String,
    registrationId: String,
    enrollment: Degree,
    id: UUID
) extends StudentLike {
  override def enrollmentId = enrollment.id

  override def status = LdapUserStatus.StudentStatus
}

object Student {
  implicit val writes: Writes[Student] = Json.writes[Student]
}

object StudentAtom {

  implicit val writes: Writes[StudentAtom] =
    (JsPath \ "systemId")
      .write[String]
      .and((JsPath \ "campusId").write[String])
      .and((JsPath \ "lastname").write[String])
      .and((JsPath \ "firstname").write[String])
      .and((JsPath \ "email").write[String])
      .and((JsPath \ "registrationId").write[String])
      .and((JsPath \ "enrollment").write[Degree](using Degree.writes))
      .and((JsPath \ "id").write[UUID])(Tuple.fromProductTyped[StudentAtom])
}
