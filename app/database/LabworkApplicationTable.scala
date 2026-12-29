package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

class LabworkApplicationTable(tag: Tag)
    extends Table[LabworkApplicationDb](tag, "LABWORKAPPLICATIONS")
    with UniqueTable
    with LabworkIdTable
    with UserIdTable {

  override def * =
    (labwork, user, lastModified, id) <> (
      {
        case (labwork, applicant, lastModified, id) =>
          LabworkApplicationDb(labwork, applicant, Set.empty, lastModified, id)
      },
      a => Some((a.labwork, a.applicant, a.lastModified, a.id))
    )

  protected override def userColumnName: String = "APPLICANT"
}

class LabworkApplicationFriendTable(tag: Tag)
    extends Table[LabworkApplicationFriend](tag, "LABWORKAPPLICATION_FRIEND")
    with UniqueTable
    with UserIdTable {
  def labworkApplication = column[UUID]("LABWORKAPPLICATION")

  override def * = (labworkApplication, user, lastModified, id).mapTo[LabworkApplicationFriend]

  protected override def userColumnName: String = "FRIEND"
}

case class LabworkApplicationDb(
    labwork: UUID,
    applicant: UUID,
    friends: Set[UUID],
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity

case class LabworkApplicationFriend(
    labworkApplication: UUID,
    friend: UUID,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity
