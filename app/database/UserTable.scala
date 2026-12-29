package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import database.helper.UserStatus
import database.helper.UserStatus._
import models._
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

class UserTable(tag: Tag) extends Table[UserDb](tag, "USERS") with UniqueTable {
  def disabledAt = column[Option[Timestamp]]("DISABLED_AT")

  def campusId = column[Option[String]]("CAMPUS_ID")

  def lastname = column[String]("LASTNAME")

  def firstname = column[String]("FIRSTNAME")

  def email = column[String]("EMAIL")

  def registrationId = column[Option[String]]("REGISTRATION_ID")

  def enrollment = column[Option[UUID]]("ENROLLMENT")

  def status = column[String]("STATUS")

  override def * =
    (
      campusId,
      lastname,
      firstname,
      email,
      status,
      registrationId,
      enrollment,
      lastModified,
      disabledAt,
      id
    ) <> (mapRow, unmapRow)

  def mapRow: (
      (
          Option[String],
          String,
          String,
          String,
          String,
          Option[String],
          Option[UUID],
          Timestamp,
          Option[Timestamp],
          UUID
      )
  ) => UserDb = {
    case (
          campusId,
          lastname,
          firstname,
          email,
          status,
          registrationId,
          enrollment,
          lastModified,
          disabledAt,
          id
        ) =>
      UserDb(
        campusId.getOrElse(UserDb.MissingCampusId),
        lastname,
        firstname,
        email,
        UserStatus(status).get,
        registrationId,
        enrollment,
        lastModified,
        disabledAt,
        id
      )
  }

  def unmapRow: UserDb => Option[
    (
        Option[String],
        String,
        String,
        String,
        String,
        Option[String],
        Option[UUID],
        Timestamp,
        Option[Timestamp],
        UUID
    )
  ] = { user =>
    Option(
      (
        Option.unless(user.campusId == UserDb.MissingCampusId)(user.campusId),
        user.lastname,
        user.firstname,
        user.email,
        user.status.label,
        user.registrationId,
        user.enrollment,
        user.lastModified,
        user.disabledAt,
        user.id
      )
    )
  }
}

object UserDb {
  // Existing user JSON and backups use this marker. In PostgreSQL an unlinked account has NULL.
  val MissingCampusId = "???"

  def hasCampusId(value: String): Boolean = value.nonEmpty && value != MissingCampusId
}

case class UserDb(
    campusId: String,
    lastname: String,
    firstname: String,
    email: String,
    status: UserStatus,
    registrationId: Option[String],
    enrollment: Option[UUID],
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    disabledAt: Option[Timestamp] = None,
    id: UUID = UUID.randomUUID
) extends UniqueDbModel[User] {

  override def toUniqueEntity: User =
    status match {
      case StudentStatus =>
        Student(
          campusId,
          lastname,
          firstname,
          email,
          registrationId.get,
          enrollment.get,
          id
        )
      case EmployeeStatus =>
        Employee(campusId, lastname, firstname, email, id)
      case LecturerStatus =>
        Lecturer(campusId, lastname, firstname, email, id)
    }
}
