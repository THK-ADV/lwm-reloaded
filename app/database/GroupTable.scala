package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.Group
import models.UniqueDbModel
import models.UniqueEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

class GroupTable(tag: Tag) extends Table[GroupDb](tag, "GROUP") with UniqueTable with LabworkIdTable with LabelTable {

  override def * =
    (label, labwork, lastModified, id) <> (
      { case (label, labwork, lastModified, id) => GroupDb(label, labwork, Set.empty, lastModified, id) },
      g => Some((g.label, g.labwork, g.lastModified, g.id))
    )
}

class GroupMembershipTable(tag: Tag)
    extends Table[GroupMembership](tag, "GROUP_MEMBERSHIP")
    with UniqueTable
    with GroupIdTable
    with UserIdTable {

  protected override def userColumnName: String = "STUDENT"

  override def * = (group, user, id).mapTo[GroupMembership]
}

case class GroupDb(
    label: String,
    labwork: UUID,
    members: Set[UUID],
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    id: UUID = UUID.randomUUID
) extends UniqueDbModel[Group] {
  override def toUniqueEntity: Group = Group(label, labwork, members, id)
}

case class GroupMembership(group: UUID, student: UUID, id: UUID = UUID.randomUUID) extends UniqueEntity
