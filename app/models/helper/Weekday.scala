package models.helper

import java.time.DayOfWeek
import java.time.LocalDate

object Weekday {

  implicit val ordering: Ordering[Weekday] = (x: Weekday, y: Weekday) => x.compareTo(y)

  def toDay(date: LocalDate): Weekday = toDay(date.getDayOfWeek.getValue)

  def toDay(i: Int): Weekday =
    (i - 1) % 7 match {
      case 0 => Monday
      case 1 => Tuesday
      case 2 => Wednesday
      case 3 => Thursday
      case 4 => Friday
      case 5 => Saturday
      case 6 => Sunday
      case _ => NoDay
    }
}

sealed abstract class Weekday(val index: Int) {

  import models.helper.Weekday._

  override def equals(obj: scala.Any): Boolean =
    obj match {
      case w: Weekday => index == w.index
      case _          => false
    }

  def compareTo(day: Weekday): Int = index - day.index

  def sync(date: LocalDate): LocalDate = date.plusDays(index - date.getDayOfWeek.getValue)

  def minusDays(n: Int) = toDay(index - n)

  def plusDays(n: Int) = toDay(n + index)
}

case object NoDay extends Weekday(0)

case object Monday extends Weekday(DayOfWeek.MONDAY.getValue)

case object Tuesday extends Weekday(DayOfWeek.TUESDAY.getValue)

case object Wednesday extends Weekday(DayOfWeek.WEDNESDAY.getValue)

case object Thursday extends Weekday(DayOfWeek.THURSDAY.getValue)

case object Friday extends Weekday(DayOfWeek.FRIDAY.getValue)

case object Saturday extends Weekday(DayOfWeek.SATURDAY.getValue)

case object Sunday extends Weekday(DayOfWeek.SUNDAY.getValue)
