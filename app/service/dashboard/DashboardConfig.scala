package service.dashboard

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

case class DashboardConfig(
    atomic: Boolean,
    numberOfUpcomingElements: Option[Int],
    entriesSinceNow: Boolean,
    sortedByDate: Boolean,
    ownEntriesOnly: Boolean,
) {
  def select[A](entries: Seq[A])(labwork: A => UUID, time: A => (LocalDate, LocalTime)): Seq[A] = {
    val selected = numberOfUpcomingElements.fold(entries) { n =>
      entries.groupBy(labwork).valuesIterator.flatMap(_.take(n)).toSeq
    }
    if (sortedByDate) selected.sortBy(time) else selected
  }
}
