package models

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import play.api.libs.json.Json
import play.api.libs.json.Reads
import utils.date.DateTimeJsonFormatter._

case class ReportCardRescheduledProtocol(
    reportCardEntry: UUID,
    date: LocalDate,
    start: LocalTime,
    end: LocalTime,
    room: UUID,
    reason: Option[String] = None
)

object ReportCardRescheduledProtocol {
  implicit val reads: Reads[ReportCardRescheduledProtocol] = Json.reads[ReportCardRescheduledProtocol]
}
