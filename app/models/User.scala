package models

import database.helper.UserStatus
import play.api.libs.json.Json
import play.api.libs.json.Writes

trait User extends UniqueEntity {

  def campusId: String

  def lastname: String

  def firstname: String

  def email: String

  def status: UserStatus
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
