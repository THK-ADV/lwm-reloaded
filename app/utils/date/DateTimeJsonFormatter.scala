package utils.date

import java.time.LocalDate
import java.time.LocalDateTime
import java.time.LocalTime

import scala.util.Try

import play.api.libs.json._

object DateTimeJsonFormatter extends DateTimeFormatterPattern {

  implicit val writeLocalDateTime: Writes[LocalDateTime] = Writes.temporalWrites(dateTimeFormatter)
  implicit val writeLocalDate: Writes[LocalDate]         = Writes.temporalWrites(dateFormatter)
  implicit val writeLocalTime: Writes[LocalTime]         = Writes.temporalWrites(timeFormatter)

  implicit val readLocalDate: Reads[LocalDate] = parsed(LocalDate.parse(_, dateFormatter))
  implicit val readLocalTime: Reads[LocalTime] = parsed(LocalTime.parse(_, timeFormatter))

  private def parsed[A](parse: String => A): Reads[A] =
    Reads.StringReads.flatMapResult(s => Try(parse(s)).fold(e => JsError(e.getMessage), JsSuccess(_)))
}
