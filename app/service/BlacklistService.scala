package service

import java.time.LocalDate

import database.BlacklistDb

object BlacklistService {

  /** Blocks every day from `start` to `end`, both included. */
  def fromRange(label: String, start: LocalDate, end: LocalDate): List[BlacklistDb] =
    Iterator
      .iterate(start)(_.plusDays(1))
      .takeWhile(!_.isAfter(end))
      .map(BlacklistDb.entireDay(label, _, global = true))
      .toList
}
