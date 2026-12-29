package utils

import java.sql.Date
import java.sql.Time
import java.sql.Timestamp
import java.time.format.DateTimeParseException
import java.time.LocalDate
import java.time.LocalDateTime
import java.time.LocalTime

import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec
import utils.date.DateTimeOps._

final class DateTimeOpsSpec extends AnyWordSpec with TestBaseDefinition {

  "DateTimeOps" should {

    "keep days and clock times across the database types, also around daylight-saving transitions" in {
      for (
        (day, time) <- List(
          "1970-01-01" -> "00:00:00",
          "2026-03-29" -> "01:59:59",
          "2026-03-29" -> "03:00:00",
          "2026-10-25" -> "02:30:00",
          "2026-12-31" -> "23:59:59"
        )
      ) {
        val (date, clock, dateTime) =
          (LocalDate.parse(day), LocalTime.parse(time), LocalDateTime.parse(s"${day}T$time"))

        date.sqlDate shouldBe Date.valueOf(day)
        date.sqlDate.localDate shouldBe date
        clock.sqlTime shouldBe Time.valueOf(time)
        clock.sqlTime.localTime shouldBe clock
        dateTime.timestamp shouldBe Timestamp.valueOf(s"$day $time")
        dateTime.timestamp.dateTime shouldBe dateTime
      }
    }

    "read days and times from text" in {
      "2008-12-31".localDate.success.value shouldBe LocalDate.of(2008, 12, 31)
      "2010:10-17".localDate.failure.exception shouldBe a[DateTimeParseException]
      "13:37:08".localTime.success.value shouldBe LocalTime.of(13, 37, 8)
      "14:05".localTime.failure.exception shouldBe a[DateTimeParseException]
    }
  }
}
