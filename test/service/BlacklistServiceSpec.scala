package service

import java.time.LocalDate

import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec
import service.BlacklistService.fromRange
import utils.date.DateTimeOps._

final class BlacklistServiceSpec extends AnyWordSpec with TestBaseDefinition {

  "A BlacklistServiceSpec" should {
    "block every day of a range including its end" in {
      val start  = LocalDate.of(2019, 1, 28)
      val end    = LocalDate.of(2019, 2, 5)
      val result = fromRange("test", start, end)

      result.map(_.date.localDate) shouldBe
        (28 to 31).map(LocalDate.of(2019, 1, _)) ++ (1 to 5).map(LocalDate.of(2019, 2, _))
      result.map(b => (b.label, b.start.toString, b.end.toString, b.global)).distinct shouldBe
        List(("test", "00:00:00", "23:59:59", true))
      fromRange("test", start, start) should have size 1
      fromRange("test", end, start) shouldBe empty
    }
  }
}
