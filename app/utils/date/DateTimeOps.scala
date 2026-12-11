package utils.date

import java.sql.Date
import java.sql.Time
import java.sql.Timestamp
import java.time.temporal.ChronoUnit
import java.time.LocalDate
import java.time.LocalDateTime
import java.time.LocalTime

import scala.util.Try

import models.genesis.ScheduleEntryGen
import models.helper.TimetableDateEntry
import models.ScheduleEntryAtom

object DateTimeOps extends DateTimeFormatterPattern {

  implicit class LocalDateConverter(val date: LocalDate) {
    def sqlDate: Date = Date.valueOf(date)
  }

  implicit class LocalTimeConverter(val time: LocalTime) {
    def sqlTime: Time = Time.valueOf(time)
  }

  implicit class LocalDateTimeConverter(val date: LocalDateTime) {
    def timestamp: Timestamp = Timestamp.valueOf(date.truncatedTo(ChronoUnit.MILLIS))
  }

  implicit class SqlTimeConverter(val time: Time) {
    def localTime: LocalTime = time.toLocalTime
  }

  implicit class SqlDateConverter(val date: Date) {
    def localDate: LocalDate = date.toLocalDate
  }

  implicit class SqlTimestampConverter(val timestamp: Timestamp) {
    def dateTime: LocalDateTime = timestamp.toLocalDateTime
  }

  implicit class StringConverter(val string: String) {
    def localDate: Try[LocalDate] = Try(LocalDate.parse(string, dateFormatter))

    def localTime: Try[LocalTime] = Try(LocalTime.parse(string, timeFormatter))
  }

  def toLocalDateTime(entry: TimetableDateEntry): LocalDateTime = {
    entry.date.atTime(entry.start)
  }

  def toLocalDateTime(entry: ScheduleEntryGen): LocalDateTime = {
    entry.date.atTime(entry.start)
  }

  def toLocalDateTime(entry: ScheduleEntryAtom): LocalDateTime = {
    entry.date.atTime(entry.start)
  }

  def mapUntil[A](start: LocalDate, end: LocalDate, f: (LocalDate) => A): Seq[A] = {
    val days = ChronoUnit.DAYS.between(start, end)
    (0L until days).map(f.compose(start.plusDays))
  }

  def mapTo[A](start: LocalDate, end: LocalDate, f: (LocalDate) => A): Seq[A] = {
    mapUntil(start, end.plusDays(1), f)
  }

  final case class Interval(start: LocalDateTime, end: LocalDateTime) {
    require(!end.isBefore(start), s"end $end must not be before start $start")

    def overlaps(that: Interval): Boolean = start.isBefore(that.end) && that.start.isBefore(end)
  }

  object Interval {
    def apply(date: LocalDate, start: LocalTime, end: LocalTime): Interval =
      Interval(date.atTime(start), date.atTime(end))
  }
}
