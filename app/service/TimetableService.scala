package service

import java.time.LocalDate
import java.util.UUID

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.BlacklistDao
import dao.TimetableDao
import database.TimetableDb
import models._
import models.helper.TimetableDateEntry
import utils.date.DateTimeOps._

object TimetableService {

  def appointments(
      entries: Vector[TimetableEntry],
      start: LocalDate,
      blacklists: Vector[Blacklist],
      assignments: Vector[AssignmentEntry],
      groupCount: Int
  ): Vector[TimetableDateEntry] = {
    require(entries.nonEmpty, "timetable entries must be set")
    val week = entries
      .map { entry =>
        // Preserve the timetable's one-based week cycle and its day-zero fallback.
        val day  = ((entry.dayIndex - 1) % 7 + 1).max(0)
        val date = start.plusDays(day - start.getDayOfWeek.getValue)
        TimetableDateEntry(date, entry.start, entry.end, entry.room, entry.supervisor)
      }
      .sortBy(toLocalDateTime)
    val blocked = blacklists.groupMap(_.date)(b => Interval(b.date, b.start, b.end))

    // Repeat the sorted week only as far as the assignments require.
    val available = Iterator
      .iterate(0L)(_ + 1)
      .flatMap { offset =>
        week.iterator.map(e => e.copy(date = e.date.plusWeeks(offset)))
      }
      .filterNot { entry =>
        val slot = Interval(entry.date, entry.start, entry.end)
        blocked.get(entry.date).exists(_.exists(slot.overlaps))
      }

    assignments
      .sortBy(_.index)
      .iterator
      .zipWithIndex
      .flatMap {
        case (assignment, index) =>
          val skip = if (index == 0) 0 else groupCount * (assignment.duration - 1)
          available.drop(skip).take(groupCount)
      }
      .toVector
  }

  def removeBlacklistFromTimetable(
      blacklistDao: BlacklistDao,
      timetableDao: TimetableDao
  )(blacklistId: UUID, timetableId: UUID)(
      implicit executionContext: ExecutionContext
  ): Future[(Timetable, Option[Blacklist])] = {
    for {
      maybeBlacklist <- blacklistDao.getSingle(blacklistId, atomic = false) if maybeBlacklist.isDefined
      maybeTimetable <- timetableDao.getSingle(timetableId, atomic = false) if maybeTimetable.isDefined
      blacklist = maybeBlacklist.get
      timetable = maybeTimetable.get.asInstanceOf[Timetable]
      _         = if (!timetable.localBlacklist.contains(blacklistId))
        throw new Throwable(s"blacklist $blacklist is not a local blacklist in $timetable")
      updated <- timetableDao.update(
        TimetableDb(
          timetable.labwork,
          timetable.entries,
          timetable.start.sqlDate,
          timetable.localBlacklist - blacklist.id,
          id = timetable.id
        )
      )
      removed <-
        if (blacklist.global) Future.successful(None)
        else blacklistDao.invalidate(blacklistId).map(b => Some(b.toUniqueEntity))
    } yield (updated.toUniqueEntity, removed)
  }
}
