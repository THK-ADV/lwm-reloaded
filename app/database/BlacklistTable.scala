package database

import java.sql.Date
import java.sql.Time
import java.sql.Timestamp
import java.time.LocalDate
import java.time.LocalDateTime
import java.util.UUID

import models.Blacklist
import models.UniqueDbModel
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._

class BlacklistTable(tag: Tag)
    extends Table[BlacklistDb](tag, "BLACKLIST")
    with UniqueTable
    with LabelTable
    with DateStartEndTable {
  def global = column[Boolean]("GLOBAL")

  override def * = (label, date, start, end, global, lastModified, id).mapTo[BlacklistDb]
}

case class BlacklistDb(
    label: String,
    date: Date,
    start: Time,
    end: Time,
    global: Boolean,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    id: UUID = UUID.randomUUID
) extends UniqueDbModel[Blacklist] {
  override def toUniqueEntity: Blacklist = Blacklist(label, date.localDate, start.localTime, end.localTime, global, id)
}

object BlacklistDb {

  import models.Blacklist.endOfDay
  import models.Blacklist.startOfDay

  def entireDay(label: String, date: LocalDate, global: Boolean): BlacklistDb = entireDay(label, date.sqlDate, global)

  def entireDay(label: String, date: Date, global: Boolean): BlacklistDb =
    BlacklistDb(label, date, startOfDay.sqlTime, endOfDay.sqlTime, global)
}
