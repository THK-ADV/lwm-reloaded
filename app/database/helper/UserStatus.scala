package database.helper

import slick.jdbc.PostgresProfile.api._

enum UserStatus(val label: String) {
  case EmployeeStatus extends UserStatus("employee")
  case LecturerStatus extends UserStatus("lecturer")
  case StudentStatus  extends UserStatus("student")

  def isStaff: Boolean = this != StudentStatus
}

object UserStatus {

  def apply(label: String): UserStatus =
    values
      .find(_.label == label)
      .getOrElse(
        throw new IllegalArgumentException(s"status must be ${values.map(_.label).mkString(" or ")}, but was $label")
      )

  implicit val column: BaseColumnType[UserStatus] = MappedColumnType.base[UserStatus, String](_.label, apply)
}
