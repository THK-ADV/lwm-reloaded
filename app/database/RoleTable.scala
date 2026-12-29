package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.Role
import models.UniqueDbModel
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

class RoleTable(tag: Tag) extends Table[RoleDb](tag, "ROLES") with UniqueTable with LabelTable {
  override def * = (label, lastModified, id).mapTo[RoleDb]
}

case class RoleDb(
    label: String,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    id: UUID = UUID.randomUUID
) extends UniqueDbModel[Role] {
  def toUniqueEntity: Role = Role(label, id)
}
