package utils.date

import java.time.format.DateTimeFormatter
import java.time.LocalDate

import scala.util.Try

trait DateTimeFormatterPattern {
  lazy val dateTimePattern   = "yyyy-MM-dd'T'HH:mm"
  lazy val datePattern       = "yyyy-MM-dd"
  lazy val timePattern       = "HH:mm:ss"
  lazy val dateTimeFormatter = DateTimeFormatter.ofPattern(dateTimePattern)
  lazy val dateFormatter     = DateTimeFormatter.ofPattern(datePattern)
  lazy val timeFormatter     = DateTimeFormatter.ofPattern(timePattern)

  def localDate(pattern: String): Option[LocalDate] = Try(LocalDate.parse(pattern, dateFormatter)).toOption
}
