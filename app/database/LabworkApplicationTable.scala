package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.LabworkApplication
import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter
import utils.date.DateTimeOps.SqlTimestampConverter

class LabworkApplicationTable(tag: Tag)
    extends Table[LabworkApplicationDb](tag, "LABWORKAPPLICATIONS")
    with UniqueTable
    with LabworkIdTable
    with UserIdTable {

  override def * = (labwork, user, lastModified, invalidated, id) <> (mapRow, unmapRow)

  def mapRow: ((UUID, UUID, Timestamp, Option[Timestamp], UUID)) => LabworkApplicationDb = {
    case (labwork, applicant, lastModified, invalidated, id) =>
      LabworkApplicationDb(labwork, applicant, Set.empty, lastModified, invalidated, id)
  }

  def unmapRow: LabworkApplicationDb => Option[(UUID, UUID, Timestamp, Option[Timestamp], UUID)] = { lapp =>
    Option((lapp.labwork, lapp.applicant, lapp.lastModified, lapp.invalidated, lapp.id))
  }

  def friends = TableQuery[LabworkApplicationFriendTable].filter(_.labworkApplication === id).flatMap(_.userFk)

  protected override def userColumnName: String = "APPLICANT"
}

class LabworkApplicationFriendTable(tag: Tag)
    extends Table[LabworkApplicationFriend](tag, "LABWORKAPPLICATION_FRIEND")
    with UniqueTable
    with UserIdTable {
  def labworkApplication = column[UUID]("LABWORKAPPLICATION")

  def labworkApplicationFk =
    foreignKey("LABWORKAPPLICATIONS_fkey", labworkApplication, TableQuery[LabworkApplicationTable])(_.id)

  override def * = (labworkApplication, user, lastModified, invalidated, id).mapTo[LabworkApplicationFriend]

  protected override def userColumnName: String = "FRIEND"
}

case class LabworkApplicationDb(
    labwork: UUID,
    applicant: UUID,
    friends: Set[UUID],
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    invalidated: Option[Timestamp] = None,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity {
  override def toUniqueEntity: LabworkApplication =
    LabworkApplication(labwork, applicant, friends, lastModified.dateTime, id)
}

case class LabworkApplicationFriend(
    labworkApplication: UUID,
    friend: UUID,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    invalidated: Option[Timestamp] = None,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity {
  override def toUniqueEntity = this
}
