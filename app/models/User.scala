package models

import java.util.UUID

import database.helper.LdapUserStatus
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes

trait User extends UniqueEntity {
  def systemId: String

  def campusId: String

  def lastname: String

  def firstname: String

  def email: String

  def status: LdapUserStatus
}

sealed trait UserProtocol

object UserProtocol {

  case class StudentProtocol(
      systemId: String,
      campusId: String,
      lastname: String,
      firstname: String,
      email: String,
      registrationId: String,
      enrollment: UUID
  ) extends UserProtocol

  case class EmployeeProtocol(
      systemId: String,
      campusId: String,
      lastname: String,
      firstname: String,
      email: String
  ) extends UserProtocol

  implicit val readsStudent: Reads[StudentProtocol] =
    Json.reads[StudentProtocol]

  implicit val readsEmployee: Reads[EmployeeProtocol] =
    Json.reads[EmployeeProtocol]

  implicit val reads: Reads[UserProtocol] = (json: JsValue) => {
    val enrollment     = json.\("enrollment")
    val registrationId = json.\("registrationId")

    if (enrollment.isDefined && registrationId.isDefined)
      Json.fromJson(json)(using readsStudent)
    else Json.fromJson(json)(using readsEmployee)
  }
}

object User {

  implicit val writes: Writes[User] = {
    case postgresStudent: Student =>
      Json.toJson(postgresStudent)(using Student.writes)
    case postgresStudentAtom: StudentAtom =>
      Json.toJson(postgresStudentAtom)(using StudentAtom.writes)
    case postgresEmployee: Employee =>
      Json.toJson(postgresEmployee)(using Employee.writes)
    case postgresLecturer: Lecturer =>
      Json.toJson(postgresLecturer)(using Lecturer.writes)
  }
}
