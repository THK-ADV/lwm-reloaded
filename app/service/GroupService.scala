package service

import java.util.UUID

import models.genesis.PlannedGroup
import utils.PreferenceSort

object GroupService {

  private val alphabet = 'A' to 'Z'

  def alphabeticalOrdering(amount: Int): List[String] =
    List.tabulate(amount) { index =>
      val letter = alphabet(index % alphabet.size)
      val suffix = index / alphabet.size
      if (suffix == 0) letter.toString else s"$letter-$suffix"
    }

  /** Applicants with their friends. Group boundaries depend on the preference order. */
  def groupApplicantsBy(strategy: GroupingStrategy)(applicants: Vector[(UUID, Set[UUID])]): Vector[PlannedGroup] = {
    val members = strategy.group(PreferenceSort.sort(applicants))
    alphabeticalOrdering(members.size).iterator
      .zip(members)
      .map { case (label, students) => PlannedGroup(label, students.toSet) }
      .toVector
  }
}
