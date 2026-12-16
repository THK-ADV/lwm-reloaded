package service

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec
import service.dashboard.DashboardConfig

final class DashboardConfigSpec extends AnyWordSpec with TestBaseDefinition {
  private val labA    = UUID.randomUUID()
  private val labB    = UUID.randomUUID()
  private val entries = Seq((labA, 11), (labB, 10), (labA, 9), (labB, 12))
  private val config  =
    DashboardConfig(
      atomic = true,
      numberOfUpcomingElements = Some(1),
      entriesSinceNow = true,
      sortedByDate = true,
      ownEntriesOnly = true
    )

  private def select(options: DashboardConfig) =
    options.select(entries)(_._1, e => (LocalDate.EPOCH, LocalTime.of(e._2, 0)))

  "Dashboard selection" should {
    "limit each labwork in input order before sorting by appointment" in {
      select(config) shouldBe Seq((labB, 10), (labA, 11))
      select(config.copy(numberOfUpcomingElements = Some(0))) shouldBe empty
    }

    "preserve all entries in input order when limits and sorting are disabled" in {
      select(config.copy(numberOfUpcomingElements = None, sortedByDate = false)) shouldBe entries
    }
  }
}
