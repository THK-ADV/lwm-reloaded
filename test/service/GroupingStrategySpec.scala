package service

import java.util.UUID

import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec

class GroupingStrategySpec extends AnyWordSpec with TestBaseDefinition {

  import service.GroupingStrategy._

  "A GroupingStrategySpec" should {

    "take either a positive count or an increasing range" in {
      GroupingStrategy.of(Some(5), None, None).success.value shouldBe Count(5)
      GroupingStrategy.of(None, Some(2), Some(5)).success.value shouldBe Range(2, 5)

      List((Some(0), None, None), (None, Some(5), Some(2)), (None, Some(5), None), (Some(1), Some(5), None)).foreach {
        (count, min, max) => GroupingStrategy.of(count, min, max).isFailure shouldBe true
      }
    }

    "explain why people can't be divided" in {
      val two = Vector.fill(2)(UUID.randomUUID)

      List(Count(3), Count(0), Range(0, 2)).foreach { strategy =>
        an[IllegalArgumentException] should be thrownBy strategy.group(two)
      }
      (the[IllegalArgumentException] thrownBy Count(3).group(two)).getMessage should
        include("can't divide 2 people into 3 groups")
    }

    "keep the incoming order and balance every feasible count and range" in {
      val users = Vector.fill(200)(UUID.randomUUID)
      for (size <- 1 to users.size) {
        val people                                              = users.take(size)
        def check(strategy: GroupingStrategy, count: Int): Unit = {
          val groups = strategy.group(people)
          groups.size shouldBe count
          groups.flatten shouldBe people
          val sizes = groups.map(_.size)
          sizes.max - sizes.min should be <= 1
        }

        for (n <- 1 to size) check(Count(n), n)
        for {
          min <- 1 to 20
          max <- min to 20
        } {
          val range = Range(min, max)
          (1 to size).findLast(k => min * k <= size && size <= max * k) match {
            case Some(n) => check(range, n)
            case None    => an[IllegalArgumentException] should be thrownBy range.group(people)
          }
        }
      }
    }

    "explain impossible ranges" in {
      (the[IllegalArgumentException] thrownBy Range(8, 9).group(Vector.fill(29)(UUID.randomUUID))).getMessage should
        include("can't divide 29 people into groups of 8 to 9")
    }
  }
}
