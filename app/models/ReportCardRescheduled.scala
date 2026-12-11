package models

import java.time.LocalDate
import java.time.LocalDateTime
import java.time.LocalTime
import java.util.UUID

import play.api.libs.functional.syntax._
import play.api.libs.json.JsPath
import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import utils.date.DateTimeJsonFormatter._

trait ReportCardRescheduledLike extends UniqueEntity

case class ReportCardRescheduled(
    date: LocalDate,
    start: LocalTime,
    end: LocalTime,
    room: UUID,
    reason: Option[String] = None,
    lastModified: LocalDateTime,
    id: UUID = UUID.randomUUID
) extends ReportCardRescheduledLike

case class ReportCardRescheduledProtocol(
    reportCardEntry: UUID,
    date: LocalDate,
    start: LocalTime,
    end: LocalTime,
    room: UUID,
    reason: Option[String] = None
)

case class ReportCardRescheduledAtom(
    date: LocalDate,
    start: LocalTime,
    end: LocalTime,
    room: Room,
    reason: Option[String],
    lastModified: LocalDateTime,
    id: UUID
) extends ReportCardRescheduledLike

object ReportCardRescheduledLike {

  implicit val writes: Writes[ReportCardRescheduledLike] = {
    case normal: ReportCardRescheduled   => Json.toJson(normal)(using ReportCardRescheduled.writes)
    case atom: ReportCardRescheduledAtom => Json.toJson(atom)(using ReportCardRescheduledAtom.writes)
  }
}

object ReportCardRescheduled {
  implicit val writes: Writes[ReportCardRescheduled] = Json.writes[ReportCardRescheduled]
}

object ReportCardRescheduledProtocol {
  implicit val reads: Reads[ReportCardRescheduledProtocol] = Json.reads[ReportCardRescheduledProtocol]
}

object ReportCardRescheduledAtom {

  implicit val writes: Writes[ReportCardRescheduledAtom] =
    (JsPath \ "date")
      .write[LocalDate]
      .and((JsPath \ "start").write[LocalTime])
      .and((JsPath \ "end").write[LocalTime])
      .and((JsPath \ "room").write[Room](using Room.writes))
      .and((JsPath \ "reason").writeNullable[String])
      .and((JsPath \ "lastModified").write[LocalDateTime])
      .and((JsPath \ "id").write[UUID])(Tuple.fromProductTyped[ReportCardRescheduledAtom])
}
