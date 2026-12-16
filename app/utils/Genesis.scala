package utils

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

object Genesis {
  final case class Evaluation[E](errors: Vector[E], score: Int)
  final case class Candidate[A, E](value: A, evaluation: Evaluation[E])

  def evolve[A, E](population: Vector[A], generations: Int, elite: Int)(
      evaluate: A => Evaluation[E],
      mutate: (Candidate[A, E], Boolean) => A,
      crossover: (Candidate[A, E], Candidate[A, E], Boolean) => (A, A)
  ): (Candidate[A, E], Int) = {
    require(population.nonEmpty && generations >= 0, "invalid generation parameters")

    def scored(value: A) = Candidate(value, evaluate(value))

    def reproduce(parents: Vector[Candidate[A, E]], destructive: Boolean) = {
      // Offspring can be selected immediately, but have no recorded conflicts until the next round.
      val pool                   = ArrayBuffer.from(parents)
      def pick()                 = pool(Random.nextInt(pool.size))
      def append(value: A): Unit = pool += Candidate(value, Evaluation(Vector.empty, 0))

      for (_ <- population.indices) {
        if (Random.nextBoolean()) append(mutate(pick(), destructive))
        else {
          val (left, right) = crossover(pick(), pick(), destructive)
          append(left)
          append(right)
        }
      }
      parents ++ pool.iterator.drop(parents.size).map(child => scored(child.value))
    }

    @annotation.tailrec
    def loop(
        current: Vector[Candidate[A, E]],
        round: Int,
        previous: Option[Evaluation[E]],
        repeated: Boolean
    ): (Candidate[A, E], Int) =
      if (round == generations) (current.minBy(_.evaluation.score), round)
      else
        current.find(_.evaluation.score == 0) match {
          case Some(solution) => (solution, round)
          case None           =>
            require(elite > 0, "at least one parent is required")
            val parents = current.sortBy(_.evaluation.score).take(elite)
            val best    = parents.head.evaluation
            val next    = reproduce(parents, destructive = round % 2 == 0 && repeated)
            loop(next, round + 1, Some(best), previous.contains(best))
        }

    loop(population.map(scored), 0, None, false)
  }
}
