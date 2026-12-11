package base

import java.time.Instant
import java.time.LocalDate
import java.time.LocalDateTime
import java.time.LocalTime
import java.time.ZoneId

import org.scalacheck.Arbitrary
import org.scalacheck.Gen
import org.scalatest.Suite

trait DateGenerator {
  self: Suite =>

  protected def localDate(year: Int, month: Int, day: Int): LocalDate = LocalDate.of(year, month, day)

  protected def localTime(hour: Int, minute: Int = 0, second: Int = 0, milliSeconds: Int = 0): LocalTime =
    LocalTime.of(hour, minute, second, milliSeconds * 1000000)

  protected def dateTime(
      year: Int,
      month: Int,
      day: Int,
      hour: Int,
      minute: Int,
      second: Int,
      milliSeconds: Int
  ): LocalDateTime =
    LocalDateTime.of(year, month, day, hour, minute, second, milliSeconds * 1000000)

  def dates: Gen[LocalDateTime] =
    Gen
      .choose(0L, System.currentTimeMillis)
      .map(millis => LocalDateTime.ofInstant(Instant.ofEpochMilli(millis), ZoneId.systemDefault))

  def randomLocalDate = dates.sample.get.toLocalDate

  def randomLocalTime = dates.sample.get.toLocalTime

  implicit val arbitraryDateTime: Arbitrary[LocalDateTime] = Arbitrary(dates)

  implicit val arbitraryLocalTime: Arbitrary[LocalTime] = Arbitrary(dates.map(_.toLocalTime))

  implicit val arbitraryLocalDate: Arbitrary[LocalDate] = Arbitrary(dates.map(_.toLocalDate))
}
