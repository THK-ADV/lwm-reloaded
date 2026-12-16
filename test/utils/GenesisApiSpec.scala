package utils

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import utils.Genesis._

final class GenesisApiSpec extends AnyWordSpec with Matchers {
  "A genetic algorithm" should {
    "stop on the first perfect generation and retain the corresponding evaluation" in {
      val (best, round) = evolve[Int, Int](Vector(4), 12, 1)(
        n => Evaluation(Vector(n), n),
        (parent, _) => parent.value - 1,
        (left, right, _) => (left.value - 1, right.value - 1)
      )
      round shouldBe 4
      best shouldBe Candidate(0, Evaluation(Vector(0), 0))
    }

    "select the best initial candidate at a zero generation limit" in {
      val (best, round) = evolve[Int, Int](Vector(5, 2, 4), 0, 1)(
        n => Evaluation(Vector(n), n),
        (_, _) => fail("unexpected mutation"),
        (_, _, _) => fail("unexpected crossover")
      )
      round shouldBe 0
      best shouldBe Candidate(2, Evaluation(Vector(2), 2))
    }

    "switch strategies on even rounds after two identical best evaluations" in {
      val strategies                  = Vector.newBuilder[Boolean]
      def child(destructive: Boolean) = {
        strategies += destructive
        2
      }
      val (best, round) = evolve[Int, Int](Vector(1), 5, 1)(
        n => Evaluation(Vector(n), n),
        (_, destructive) => child(destructive),
        (_, _, destructive) => (child(destructive), 2)
      )
      round shouldBe 5
      best.value shouldBe 1
      strategies.result() shouldBe Vector(false, false, true, false, true)
    }
  }
}
