package service

import java.util.UUID

import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec
import service.GroupingStrategy._

class GroupServiceSpec extends AnyWordSpec with TestBaseDefinition {

  "A GroupServiceSpec" should {
    "label groups from A to Z, then from A-1 to Z-1 and so on" in {
      val letters = ('A' to 'Z').map(_.toString)
      val labels  = letters ++ letters.map(_ + "-1") ++ letters.map(_ + "-2")

      for (amount <- List(-1, 0, 20, 26, 30, 57))
        GroupService.alphabeticalOrdering(amount) shouldBe labels.take(amount)
    }

    "divide all applicants into labelled groups" in {
      val users = Vector.fill(100)(UUID.randomUUID)

      for ((strategy, labels) <- List(Count(8) -> ('A' to 'H'), Range(13, 15) -> ('A' to 'G'))) {
        val groups = GroupService.groupApplicantsBy(strategy)(users.map(_ -> Set.empty))
        groups.map(_.label) shouldBe labels.map(_.toString)
        groups.flatMap(_.members) should contain theSameElementsAs users
      }
    }
  }
}
