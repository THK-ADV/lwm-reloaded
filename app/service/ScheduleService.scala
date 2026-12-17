package service

import java.util.UUID

import scala.collection.immutable.BitSet
import scala.util.Random

import models.genesis.Conflict
import models.genesis.PlannedEntry
import models.genesis.PlannedGroup
import models.genesis.RivalEntry
import models.genesis.SchedulePlan
import models.genesis.SchedulePreview
import models.helper.TimetableDateEntry
import models.helper.TimetablePlan
import utils.date.DateTimeOps.Interval
import utils.Genesis
import utils.Genesis.Candidate
import utils.Genesis.Evaluation

object ScheduleService {

  /** A group during generation. Students are numbered, so shared members are found with bit operations. */
  private[service] final case class Team(group: Int, members: BitSet)

  private[service] final case class Clash(slot: Int, team: Team, members: BitSet)

  /**
   * The order in which the groups attend every assignment: the appointment `i` belongs to the team `i % size`. Hence all
   * groups have the same number of appointments and keep their members over the semester.
   */
  private[service] type Rotation = Vector[Team]
}

final class ScheduleService(pops: Int, gens: Int, elite: Int) {
  import ScheduleService._

  private type Plan = Candidate[Rotation, Clash]

  def generate(
      labwork: UUID,
      timetable: TimetablePlan,
      groups: Vector[PlannedGroup],
      durations: Vector[Int],
      rivals: Vector[RivalEntry],
      populationSize: Option[Int] = None,
      generations: Option[Int] = None,
      eliteSize: Option[Int] = None
  ): SchedulePreview = {
    val slots    = TimetableService.appointments(timetable, durations, groups.size)
    val students = groups.flatMap(_.members).distinct
    val numberOf = students.zipWithIndex.toMap
    val teams    = groups.indices.map(i => Team(i, BitSet.fromSpecific(groups(i).members.map(numberOf)))).toVector
    val size     = populationSize.getOrElse(pops)
    require(size > 0, "population size must be positive")

    val (best, fitness) = Genesis.evolve(
      Vector.fill(size)(Random.shuffle(teams)),
      generations.getOrElse(gens),
      eliteSize.getOrElse(elite)
    )(evaluator(slots, rivals, numberOf), mutate, crossover)

    val planned = best.value
      .map(team => groups(team.group).copy(members = team.members.iterator.map(students).toSet))
    val entries = slots.zipWithIndex.map {
      case (slot, i) =>
        PlannedEntry(slot.date, slot.start, slot.end, slot.room, slot.supervisor, planned(i % planned.size).id)
    }
    val conflicts = best.evaluation.errors.map { clash =>
      val slot = slots(clash.slot)
      val name = groups(clash.team.group).label
      Conflict(slot.date, slot.start, slot.end, name, clash.members.iterator.map(students).toVector)
    }
    SchedulePreview(SchedulePlan(labwork, planned, entries), conflicts, fitness)
  }

  private def pick[A](values: Vector[A]): A = values(Random.nextInt(values.size))

  private def pick(members: BitSet): Int = members.iterator.drop(Random.nextInt(members.size)).next()

  private def otherPosition(teams: Rotation, position: Int): Int =
    if (teams.size == 1) position else (position + 1 + Random.nextInt(teams.size - 1)) % teams.size

  private def swapTeams(teams: Rotation, left: Int): Rotation = {
    val right = otherPosition(teams, left)
    teams.updated(left, teams(right)).updated(right, teams(left))
  }

  private def exchange(teams: Rotation, left: Int, right: Int): Rotation =
    teams.map { team =>
      val hasLeft = team.members(left)
      if (hasLeft == team.members(right)) team
      else team.copy(members = if (hasLeft) team.members - left + right else team.members - right + left)
    }

  private def mutate(plan: Plan, destructive: Boolean): Rotation = {
    val teams = plan.value
    if (!destructive) swapTeams(teams, Random.nextInt(teams.size))
    else if (plan.evaluation.errors.isEmpty) teams
    else {
      val clash = pick(plan.evaluation.errors)
      val other = teams(otherPosition(teams, clash.slot % teams.size))
      exchange(teams, pick(clash.members), pick(other.members))
    }
  }

  private def crossover(left: Plan, right: Plan, destructive: Boolean): (Rotation, Rotation) = {
    def exchangeMember(plan: Plan, other: Rotation): Rotation =
      if (plan.evaluation.errors.isEmpty) plan.value
      else {
        val student = pick(pick(plan.evaluation.errors).members)
        val partner = other.find(!_.members(student)).getOrElse(pick(other))
        exchange(plan.value, student, partner.members.head)
      }

    def swapClash(plan: Plan): Rotation = swapTeams(plan.value, pick(plan.evaluation.errors).slot % plan.value.size)

    if (destructive) (exchangeMember(left, right.value), exchangeMember(right, left.value))
    else if (left.evaluation.errors.isEmpty || right.evaluation.errors.isEmpty) (left.value, right.value)
    else (swapClash(left), swapClash(right))
  }

  /** The score weighs the double-booked students with the number of affected appointments. */
  private[service] def evaluator(
      slots: Vector[TimetableDateEntry],
      rivals: Vector[RivalEntry],
      numberOf: Map[UUID, Int]
  ): Rotation => Evaluation[Clash] = {
    // All candidates have the same slots. Only the first overlap per competing entry counts.
    val slotsOf   = slots.indices.groupBy(i => slots(i).date)
    val intervals = slots.map(s => Interval(s.date, s.start, s.end))
    val overlaps  = rivals.flatMap { rival =>
      val interval = Interval(rival.date, rival.start, rival.end)
      for {
        candidates <- slotsOf.get(rival.date)
        slot       <- candidates.find(i => interval.overlaps(intervals(i)))
        members = BitSet.fromSpecific(rival.members.flatMap(numberOf.get))
        if members.nonEmpty
      } yield (slot, members)
    }.reverse

    teams => {
      val clashes = overlaps.flatMap {
        case (slot, members) =>
          val team   = teams(slot % teams.size)
          val shared = team.members & members
          Option.when(shared.nonEmpty)(Clash(slot, team, shared))
      }
      Evaluation(clashes, clashes.iterator.map(_.members.size).sum * clashes.size)
    }
  }
}
