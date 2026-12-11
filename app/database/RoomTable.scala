package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.Room
import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

class RoomTable(tag: Tag) extends Table[RoomDb](tag, "ROOMS") with UniqueTable with LabelTable with DescriptionTable {
  def capacity = column[Int]("CAPACITY")

  override def * = (label, description, capacity, lastModified, invalidated, id).mapTo[RoomDb]
}

case class RoomDb(
    label: String,
    description: String,
    capacity: Int,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    invalidated: Option[Timestamp] = None,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity {
  override def toUniqueEntity: Room = Room(label, description, capacity, id)
}
