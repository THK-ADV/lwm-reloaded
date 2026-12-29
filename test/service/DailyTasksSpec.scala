package service

import java.time.LocalTime

import scala.concurrent.duration._

import base.TestBaseDefinition
import org.apache.pekko.actor.ActorSystem
import org.scalatest.wordspec.AnyWordSpec
import play.api.Configuration

final class DailyTasksSpec extends AnyWordSpec with TestBaseDefinition {

  "Daily tasks" should {
    "start at the next occurrence of the configured time" in {
      val now = LocalTime.of(13, 37)
      DailyTasks.delay(now, now) shouldBe 0.seconds
      DailyTasks.delay(now, now.plusMinutes(5)) shouldBe 5.minutes
      DailyTasks.delay(now, now.minusMinutes(5)) shouldBe 24.hours - 5.minutes
    }

    "stay off if the configured time is invalid" in {
      val system = ActorSystem("daily-tasks")
      try new DailyTasks(system, Configuration("lwm.backup.localTime" -> "3:00"), null, null, null, null)
      finally system.terminate()
    }
  }
}
