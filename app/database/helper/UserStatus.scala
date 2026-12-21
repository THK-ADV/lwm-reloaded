package database.helper

import scala.util.Failure
import scala.util.Success
import scala.util.Try

sealed trait UserStatus {
  def label: String

  def isStaff: Boolean = this != UserStatus.StudentStatus
}

object UserStatus {

  def apply(label: String): Try[UserStatus] =
    label match {
      case EmployeeStatus.label => Success(EmployeeStatus)
      case LecturerStatus.label => Success(LecturerStatus)
      case StudentStatus.label  => Success(StudentStatus)
      case _                    =>
        Failure(
          new Throwable(
            s"status must be either ${EmployeeStatus.label}, ${LecturerStatus.label} or ${StudentStatus.label}, but was $label"
          )
        )
    }

  case object EmployeeStatus extends UserStatus {
    override val label = "employee"
  }

  case object LecturerStatus extends UserStatus {
    override val label = "lecturer"
  }

  case object StudentStatus extends UserStatus {
    override val label = "student"
  }
}
