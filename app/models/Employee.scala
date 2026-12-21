package models

import java.util.UUID

import database.helper.UserStatus
import play.api.libs.json.Json
import play.api.libs.json.Writes

case class Employee(
    campusId: String,
    lastname: String,
    firstname: String,
    email: String,
    id: UUID
) extends User {
  override def status = UserStatus.EmployeeStatus
}

object Employee {
  implicit val writes: Writes[Employee] = Json.writes[Employee]
}
