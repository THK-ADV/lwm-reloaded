package utils

import java.sql.Date
import java.sql.Time
import java.sql.Timestamp
import java.time.format.DateTimeFormatter
import java.time.format.DateTimeParseException
import java.time.LocalDate
import java.time.LocalDateTime
import java.time.LocalTime

import base.DateGenerator
import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

final class DateTimeOpsSpec
    extends AnyWordSpec
    with TestBaseDefinition
    with DateGenerator
    with ScalaCheckPropertyChecks {

  "A DateTimeOpsSpec" should {

    "test LocalDate to sql.Date conversion" in {
      import utils.date.DateTimeOps.{ LocalDateConverter, SqlDateConverter }

      forAll { (localDate: LocalDate) =>
        val sqlDate = localDate.sqlDate

        sqlDate shouldEqual Date.valueOf(s"${localDate.getYear}-${localDate.getMonthValue}-${localDate.getDayOfMonth}")
        sqlDate.localDate shouldEqual this.localDate(
          localDate.getYear,
          localDate.getMonthValue,
          localDate.getDayOfMonth
        )
      }
    }

    "test LocalTime to sql.Time conversions" in {
      import utils.date.DateTimeOps.{ LocalTimeConverter, SqlTimeConverter }

      forAll { (localTime: LocalTime) =>
        val sqlTime = localTime.sqlTime

        sqlTime shouldEqual Time.valueOf(s"${localTime.getHour}:${localTime.getMinute}:${localTime.getSecond}")
        sqlTime.localTime shouldEqual this.localTime(localTime.getHour, localTime.getMinute, localTime.getSecond)
      }
    }

    "test LocalDateTime to sql.Timestamp conversions" in {
      import utils.date.DateTimeOps.{ LocalDateTimeConverter, SqlTimestampConverter }

      forAll { (dateTime: LocalDateTime) =>
        val timestamp = dateTime.timestamp

        timestamp shouldEqual Timestamp.valueOf(dateTime.format(DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss.SSS")))
        timestamp.dateTime shouldEqual dateTime
      }
    }

    "test String to LocalDate conversions" in {
      import utils.date.DateTimeOps.StringConverter

      "1990-02-05".localDate.success.value shouldEqual localDate(1990, 2, 5)
      "2008-12-31".localDate.success.value shouldEqual localDate(2008, 12, 31)
      "2010-10-17".localDate.success.value shouldEqual localDate(2010, 10, 17)
      "2010:10-17".localDate.failure.exception shouldBe a[DateTimeParseException]
    }

    "test String to LocalTime conversions" in {
      import utils.date.DateTimeOps.StringConverter

      "13:37:00".localTime.success.value shouldEqual localTime(13, 37, 0, 0)
      "18:15:38".localTime.success.value shouldEqual localTime(18, 15, 38, 0)
      "17:01:08".localTime.success.value shouldEqual localTime(17, 1, 8, 0)
      "14:05".localTime.failure.exception shouldBe a[DateTimeParseException]
    }
  }
}
