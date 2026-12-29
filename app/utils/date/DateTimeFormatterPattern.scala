package utils.date

import java.time.format.DateTimeFormatter

trait DateTimeFormatterPattern {
  lazy val dateTimeFormatter = DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm")
  lazy val dateFormatter     = DateTimeFormatter.ISO_LOCAL_DATE // rejects 2026-02-30 instead of shifting it
  lazy val timeFormatter     = DateTimeFormatter.ofPattern("HH:mm:ss")
}
