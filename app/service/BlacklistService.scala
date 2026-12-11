package service

import java.time.LocalDate

import database.BlacklistDb

object BlacklistService {

  import utils.date.DateTimeOps.mapTo

  def blacklistDb(label: String)(date: LocalDate) =
    BlacklistDb.entireDay(label, date, global = true)

  def fromRange(label: String, start: LocalDate, end: LocalDate): List[BlacklistDb] =
    mapTo(start, end, blacklistDb(label)).toList
}
