package models

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import play.api.libs.json._
import utils.date.DateTimeJsonFormatter._

case class Blacklist(
    label: String,
    date: LocalDate,
    start: LocalTime,
    end: LocalTime,
    global: Boolean,
    id: UUID = UUID.randomUUID
) extends UniqueEntity

case class BlacklistProtocol(label: String, date: LocalDate, start: LocalTime, end: LocalTime, global: Boolean)

object Blacklist {

  val startOfDay: LocalTime = LocalTime.MIDNIGHT
  val endOfDay: LocalTime   = startOfDay.minusSeconds(1)

  implicit val writes: Writes[Blacklist] = Json.writes[Blacklist]
}

object BlacklistProtocol {
  implicit val reads: Reads[BlacklistProtocol] = Json.reads[BlacklistProtocol]
}
