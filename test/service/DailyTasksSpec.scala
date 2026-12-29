package service

import java.time.LocalDate
import java.time.LocalTime
import java.time.ZonedDateTime

import scala.concurrent.duration._
import scala.concurrent.Future

import base.TestBaseDefinition
import com.typesafe.config.ConfigFactory
import dao.BlacklistDao
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.testkit.ExplicitlyTriggeredScheduler
import org.mockito.ArgumentMatchers.any
import org.mockito.ArgumentMatchers.eq as is
import org.mockito.Mockito.timeout as within
import org.mockito.Mockito.verify
import org.mockito.Mockito.when
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.mockito.MockitoSugar
import play.api.Configuration

final class DailyTasksSpec extends AnyWordSpec with TestBaseDefinition with MockitoSugar {

  private def berlin(time: String) = ZonedDateTime.parse(s"$time[Europe/Berlin]")

  "Daily tasks" should {
    "start at the next occurrence of the configured time" in {
      val now = berlin("2026-06-01T13:37+02:00")
      DailyTasks.next(now, LocalTime.of(13, 42)) shouldBe now.plusMinutes(5)
      DailyTasks.next(now, LocalTime.of(13, 32)) shouldBe now.plusDays(1).minusMinutes(5)
      DailyTasks.next(now, LocalTime.of(13, 37)) shouldBe now.plusDays(1)
    }

    "run once a day at the same local time when the clocks change" in {
      def runs(from: String, time: LocalTime) =
        Iterator.iterate(berlin(from))(DailyTasks.next(_, time)).slice(1, 4).toList
      runs("2026-03-28T12:00+01:00", LocalTime.of(4, 0)) shouldBe
        List("2026-03-29T04:00+02:00", "2026-03-30T04:00+02:00", "2026-03-31T04:00+02:00").map(berlin)
      runs("2026-03-28T12:00+01:00", LocalTime.of(2, 30)) shouldBe
        List("2026-03-29T03:30+02:00", "2026-03-30T02:30+02:00", "2026-03-31T02:30+02:00").map(berlin)
      runs("2026-10-24T12:00+02:00", LocalTime.of(2, 30)) shouldBe
        List("2026-10-25T02:30+02:00", "2026-10-26T02:30+01:00", "2026-10-27T02:30+01:00").map(berlin)
    }

    "run every day with the configured year, even after a failure" in {
      val system = ActorSystem(
        "daily-tasks",
        ConfigFactory
          .parseString(s"pekko.scheduler.implementation = ${classOf[ExplicitlyTriggeredScheduler].getName}")
          .withFallback(ConfigFactory.load())
      )
      val semesters = mock[SemesterService]
      val holidays  = mock[BlacklistApiService]
      val year      = LocalDate.now.getYear
      when(semesters.createSemesters(any())).thenReturn(Future.failed(new Throwable("down")))
      when(holidays.fetchLegalHolidays(any())(using any())).thenThrow(new RuntimeException("down"))
      val config = Configuration(
        "lwm.semester.localTime"  -> "04:00",
        "lwm.semester.year"       -> "next",
        "lwm.blacklist.localTime" -> "05:00",
        "lwm.blacklist.year"      -> "current"
      )
      try {
        new DailyTasks(system, config, null, semesters, holidays, mock[BlacklistDao])
        val scheduler = system.scheduler.asInstanceOf[ExplicitlyTriggeredScheduler]
        for (day <- 1 to 3) {
          scheduler.timePasses(24.hours * day) // the clock stands still, so the delays add up
          verify(semesters, within(3000).atLeast(day)).createSemesters(year + 1)
          verify(holidays, within(3000).atLeast(day)).fetchLegalHolidays(is(year))(using any())
        }
      } finally system.terminate()
    }

    "stay off if the configured time is invalid" in {
      val system = ActorSystem("daily-tasks")
      try new DailyTasks(system, Configuration("lwm.backup.localTime" -> "3:00"), null, null, null, null)
      finally system.terminate()
    }
  }
}
