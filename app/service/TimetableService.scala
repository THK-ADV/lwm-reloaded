package service

import models.helper.TimetableDateEntry
import models.helper.TimetablePlan
import utils.date.DateTimeOps._

object TimetableService {

  /** `durations` are the weeks each assignment takes, in the order of the assignments. */
  def appointments(
      timetable: TimetablePlan,
      durations: Vector[Int],
      groupCount: Int
  ): Vector[TimetableDateEntry] = {
    require(timetable.entries.nonEmpty, "timetable entries must be set")
    val week = timetable.entries
      .map { entry =>
        // Preserve the timetable's one-based week cycle and its day-zero fallback.
        val day  = ((entry.dayIndex - 1) % 7 + 1).max(0)
        val date = timetable.start.plusDays(day - timetable.start.getDayOfWeek.getValue)
        TimetableDateEntry(date, entry.start, entry.end, entry.room, entry.supervisor)
      }
      .sortBy(e => e.date.atTime(e.start))
    val blocked = timetable.blocked.groupBy(_.start.toLocalDate)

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

    durations.iterator.zipWithIndex.flatMap {
      case (duration, index) =>
        val skip = if (index == 0) 0 else groupCount * (duration - 1)
        available.drop(skip).take(groupCount)
    }.toVector
  }
}
