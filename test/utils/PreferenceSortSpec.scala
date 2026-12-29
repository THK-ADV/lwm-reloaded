package utils

import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec

class PreferenceSortSpec extends AnyWordSpec with TestBaseDefinition {

  "A preference sort" should {
    "put mutual friends next to each other and those without friends at the end" in {
      val people =
        List(1 -> Set(4), 2 -> Set.empty[Int], 3 -> Set(1), 4 -> Set(1, 5), 5 -> Set(4), 6 -> Set(3), 7 -> Set(6))

      PreferenceSort.sort(people) shouldBe Vector(1, 4, 5, 3, 6, 7, 2)
    }
  }
}
