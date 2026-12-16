package service

import java.util.UUID

import models.Group
import models.LabworkApplication
import utils.PreferenceSort

object GroupService {

  private val alphabet = 'A' to 'Z'

  def alphabeticalOrdering(amount: Int): List[String] =
    List.tabulate(amount) { index =>
      val letter = alphabet(index % alphabet.size)
      val suffix = index / alphabet.size
      if (suffix == 0) letter.toString else s"$letter-$suffix"
    }

  // Group boundaries depend on the preference order.
  def sort(applicants: Vector[LabworkApplication]): Vector[UUID] = {
    val nodes = applicants.map(app => (app.applicant, app.friends))
    PreferenceSort.sort(nodes)
  }

  def groupApplicantsBy(
      strategy: GroupingStrategy
  )(applicants: Vector[LabworkApplication], labwork: UUID): Vector[Group] = {
    val members = strategy.group(sort(applicants))
    alphabeticalOrdering(members.size).iterator
      .zip(members)
      .map {
        case (label, students) => Group(label, labwork, students.toSet)
      }
      .toVector
  }
}
