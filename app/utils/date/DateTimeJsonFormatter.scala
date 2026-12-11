package utils.date

import java.time.{LocalDate, LocalDateTime, LocalTime}

import play.api.libs.json._

import scala.util.{Failure, Success, Try}

object DateTimeJsonFormatter extends DateTimeFormatterPattern {

  implicit val writeLocalDateTime: Writes[LocalDateTime] = Writes(a => JsString(a.format(dateTimeFormatter)))

  implicit val writeLocalDate: Writes[LocalDate] = Writes(a => JsString(a.format(dateFormatter)))

  implicit val writeLocalTime: Writes[LocalTime] = Writes(a => JsString(a.format(timeFormatter)))

  implicit val readLocalDate: Reads[LocalDate] = Reads { js =>
    val triedDate = jsStringValue(js).flatMap(s => Try(LocalDate.parse(s, dateFormatter)))
    jsResult(triedDate)
  }

  implicit val readLocalTime: Reads[LocalTime] = Reads { js =>
    val triedDate = jsStringValue(js).flatMap(s => Try(LocalTime.parse(s, timeFormatter)))
    jsResult(triedDate)
  }


  implicit val readLocalDateTime: Reads[LocalDateTime] = Reads { js =>
    val triedDate = jsStringValue(js).flatMap(s => Try(LocalDateTime.parse(s, dateTimeFormatter)))
    jsResult(triedDate)
  }

  protected final def jsResult[A](a: Try[A]): JsResult[A] = a match {
    case Success(s) => JsSuccess(s)
    case Failure(e) => JsError(e.getLocalizedMessage)
  }

  protected final def jsStringValue(js: JsValue): Try[String] = Try(js.as[JsString].value)
}
