package service

import java.time.LocalDate
import java.util.UUID

import scala.util.Random

import models._
import models.genesis.Conflict
import models.genesis.ScheduleEntryGen
import models.genesis.ScheduleGen
import utils.date.DateTimeOps.Interval
import utils.Genesis
import utils.Genesis.Candidate
import utils.Genesis.Evaluation

final class ScheduleService(pops: Int, gens: Int, elite: Int) {
  private type Plan = Candidate[ScheduleGen, Conflict]

  def generate(
      labwork: UUID,
      timetable: Vector[TimetableEntry],
      start: LocalDate,
      blacklists: Vector[Blacklist],
      groups: Vector[Group],
      assignments: Vector[AssignmentEntry],
      competitors: Vector[ScheduleGen],
      populationSize: Option[Int] = None,
      generations: Option[Int] = None,
      eliteSize: Option[Int] = None
  ): (Candidate[ScheduleGen, Conflict], Int) = {
    val slots = TimetableService.appointments(timetable, start, blacklists, assignments, groups.size)
    val size  = populationSize.getOrElse(pops)
    require(size > 0, "population size must be positive")
    val population = Vector.fill(size) {
      val order   = Random.shuffle(groups)
      val entries = Vector.tabulate(slots.size) { index =>
        val slot = slots(index)
        ScheduleEntryGen(slot.start, slot.end, slot.date, slot.room, slot.supervisor, order(index % order.size))
      }
      ScheduleGen(labwork, entries)
    }

    val evaluate = evaluator(population.head, competitors, assignments.size)
    Genesis.evolve(population, generations.getOrElse(gens), eliteSize.getOrElse(elite))(evaluate, mutate, crossover)
  }

  private def pick[A](values: Vector[A]): A = values(Random.nextInt(values.size))

  private def otherGroup(schedule: ScheduleGen, group: Group): Group = {
    val alternatives = schedule.entries.filterNot(_.group.id == group.id)
    if (alternatives.isEmpty) group else pick(alternatives).group
  }

  private def swapGroups(schedule: ScheduleGen, left: Group): ScheduleGen = {
    val right = otherGroup(schedule, left)
    schedule.copy(entries = schedule.entries.map { entry =>
      if (entry.group.id == left.id) entry.copy(group = right)
      else if (entry.group.id == right.id) entry.copy(group = left)
      else entry
    })
  }

  private def exchange(schedule: ScheduleGen, left: UUID, right: UUID): ScheduleGen =
    schedule.copy(entries = schedule.entries.map { entry =>
      val members = entry.group.members
      if (members.contains(left) == members.contains(right)) entry
      else {
        val swapped = if (members.contains(left)) members - left + right else members - right + left
        entry.copy(group = entry.group.copy(members = swapped))
      }
    })

  private def mutate(plan: Plan, destructive: Boolean): ScheduleGen = {
    val schedule = plan.value
    if (!destructive) swapGroups(schedule, pick(schedule.entries).group)
    else if (plan.evaluation.errors.isEmpty) schedule
    else {
      val conflict = pick(plan.evaluation.errors)
      val other    = otherGroup(schedule, conflict.group)
      exchange(schedule, pick(conflict.members), pick(other.members.toVector))
    }
  }

  private def crossover(left: Plan, right: Plan, destructive: Boolean): (ScheduleGen, ScheduleGen) = {
    def exchangeMember(plan: Plan, other: ScheduleGen): ScheduleGen =
      if (plan.evaluation.errors.isEmpty) plan.value
      else {
        val student = pick(pick(plan.evaluation.errors).members)
        val partner = other.entries.find(e => !e.group.members.contains(student)).getOrElse(pick(other.entries))
        exchange(plan.value, student, partner.group.members.head)
      }

    if (destructive) (exchangeMember(left, right.value), exchangeMember(right, left.value))
    else if (left.evaluation.errors.isEmpty || right.evaluation.errors.isEmpty) (left.value, right.value)
    else
      (
        swapGroups(left.value, pick(left.evaluation.errors).group),
        swapGroups(right.value, pick(right.evaluation.errors).group)
      )
  }

  private[service] def evaluator(
      template: ScheduleGen,
      competitors: Vector[ScheduleGen],
      appointments: Int
  ): ScheduleGen => Evaluation[Conflict] = {
    // All candidates have the same slots. Only the first overlap per competing entry counts.
    val slots     = template.entries.indices.groupBy(i => template.entries(i).date)
    val intervals = template.entries.map(e => Interval(e.date, e.start, e.end))
    val overlaps  = competitors.iterator
      .flatMap(_.entries)
      .flatMap { rival =>
        val interval = Interval(rival.date, rival.start, rival.end)
        slots.get(rival.date).flatMap(_.find(i => interval.overlaps(intervals(i)))).map(_ -> rival.group.members)
      }
      .toVector
      .reverse

    schedule => {
      val counts    = schedule.entries.groupMapReduce(_.group)(_ => 1)(_ + _)
      val penalty   = if (counts.valuesIterator.forall(_ == appointments)) 0 else 1000
      val conflicts = overlaps.flatMap {
        case (index, members) =>
          val entry  = schedule.entries(index)
          val shared = entry.group.members.intersect(members)
          Option.when(shared.nonEmpty)(Conflict(entry, shared.toVector, entry.group))
      }
      Evaluation(conflicts, (penalty + conflicts.iterator.map(_.members.size).sum) * conflicts.size)
    }
  }
}
