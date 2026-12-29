package utils.date

import java.time.format.DateTimeFormatter

trait DateTimeFormatterPattern {
  lazy val dateTimeFormatter = DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm")
  lazy val dateFormatter     = DateTimeFormatter.ofPattern("yyyy-MM-dd")
  lazy val timeFormatter     = DateTimeFormatter.ofPattern("HH:mm:ss")
}
