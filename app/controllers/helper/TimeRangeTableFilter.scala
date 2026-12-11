package controllers.helper

import scala.util.Failure
import scala.util.Try

import dao.helper.TableFilter
import database.DateStartEndTable
import slick.jdbc.PostgresProfile.api._

trait TimeRangeTableFilter[T <: Table[?] & DateStartEndTable] extends TableFilter[T] with TimeRangeFilter {

  import dao.helper.TableFilter._
  import utils.date.DateTimeOps.LocalDateConverter
  import utils.date.DateTimeOps.LocalTimeConverter
  import utils.date.DateTimeOps.StringConverter

  def makeTimeRangeFilter(attribute: String, value: String): Try[TableFilterPredicate] = {
    (attribute, value) match {
      case (`dateAttribute`, d)  => d.localDate.map(_.sqlDate).map(onDateFilter)
      case (`startAttribute`, s) => s.localTime.map(_.sqlTime).map(onStartFilter)
      case (`endAttribute`, e)   => e.localTime.map(_.sqlTime).map(onEndFilter)
      case (`sinceAttribute`, s) => s.localDate.map(_.sqlDate).map(sinceFilter)
      case (`untilAttribute`, u) => u.localDate.map(_.sqlDate).map(untilFilter)
      case _                     => Failure(new Throwable(s"Unknown attribute $attribute"))
    }
  }
}
