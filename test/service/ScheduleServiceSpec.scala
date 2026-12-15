package service

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import base.TestBaseDefinition
import models._
import models.genesis._
import org.scalatest.wordspec.AnyWordSpec

final class ScheduleServiceSpec extends AnyWordSpec with TestBaseDefinition {
  private val monday                                = LocalDate.of(2026, 1, 5)
  private val lab                                   = UUID.randomUUID()
  private val room                                  = UUID.randomUUID()
  private val student                               = UUID.randomUUID()
  private val group                                 = Group("A", lab, Set(student))
  private val service                               = new ScheduleService(3, 5, 2)
  private def hour(h: Int)                          = LocalTime.of(h, 0)
  private def slot(day: Int, h: Int)                = TimetableEntry(Set.empty, room, day, hour(h), hour(h + 1))
  private def assignment(index: Int, duration: Int) =
    AssignmentEntry(lab, index, "", Set.empty, duration, UUID.randomUUID())

  "Schedule generation" should {
    "align weekdays to the start week and wrap indices after Sunday" in {
      val slots = Vector(slot(7, 9), slot(8, 10), slot(1, 9))
      val dates = TimetableService.appointments(slots, monday.plusDays(3), Vector.empty, Vector(assignment(0, 1)), 3)
      dates.map(_.date) shouldBe Vector(monday, monday, monday.plusDays(6))
    }

    "skip blocked appointments and duration gaps across weeks" in {
      val slots              = Vector(slot(3, 10), slot(1, 10), slot(1, 9))
      val blocks             = Vector(Blacklist("", monday, hour(9), hour(10), true))
      val assignments        = Vector(assignment(1, 2), assignment(0, 3), assignment(2, 1))
      val (best, generation) =
        service.generate(lab, slots, monday, blocks, Vector(group), assignments, Vector.empty)
      generation shouldBe 0
      best.evaluation.score shouldBe 0
      best.value.entries.map(e => (e.date, e.start)) shouldBe Vector(
        (monday, hour(10)),
        (monday.plusWeeks(1), hour(9)),
        (monday.plusWeeks(1), hour(10))
      )
    }

    "score only the first overlapping slot per competitor and retain conflict order" in {
      val competitor = ScheduleEntryGen(hour(9), hour(11), monday, room, Set.empty, group)
      val schedule   = ScheduleGen(lab, Vector(competitor.copy(end = hour(10)), competitor.copy(start = hour(10))))
      val rivals     = ScheduleGen(
        lab,
        Vector(competitor, competitor.copy(start = hour(10)), competitor.copy(date = monday.plusDays(1)))
      )
      val result = service.evaluator(schedule, Vector(rivals), 2)(schedule)
      result.score shouldBe 4
      result.errors.map(_.entry.start) shouldBe List(hour(10), hour(9))
      result.errors.map(_.members) shouldBe List(Vector(student), Vector(student))
      service.evaluator(schedule, Vector(rivals), 1)(schedule).score shouldBe 2004
    }

    "preserve group membership and appointment counts through repeated conflicts" in {
      val groups   = Vector.tabulate(4)(i => Group(i.toString, lab, Vector.fill(3)(UUID.randomUUID()).toSet))
      val students = groups.flatMap(_.members)
      val slots    = Vector.tabulate(4)(i => slot(1, 9 + i))
      val rivals   =
        slots.map(s => ScheduleEntryGen(s.start, s.end, monday, room, Set.empty, group.copy(members = students.toSet)))
      val (best, round) = service.generate(
        lab,
        slots,
        monday,
        Vector.empty,
        groups,
        Vector(assignment(0, 1), assignment(1, 1)),
        Vector(ScheduleGen(lab, rivals))
      )
      round shouldBe 5
      best.evaluation.score shouldBe 48
      val rounds = best.value.entries.grouped(groups.size).map(_.map(_.group)).toVector
      rounds.size shouldBe 2
      rounds.head shouldBe rounds.last
      rounds.head.map(_.id) should contain theSameElementsAs groups.map(_.id)
      rounds.head.flatMap(_.members) should contain theSameElementsAs students
    }

    "keep every group together across rounds when no conflict can be resolved" in {
      val rival              = ScheduleGen(lab, Vector(ScheduleEntryGen(hour(9), hour(10), monday, room, Set.empty, group)))
      val (best, generation) = service.generate(
        lab,
        Vector(slot(1, 9)),
        monday,
        Vector.empty,
        Vector(group),
        Vector(assignment(0, 1)),
        Vector(rival),
        generations = Some(3)
      )
      generation shouldBe 3
      best.evaluation.score shouldBe 1
      best.value.entries.map(_.group) shouldBe Vector(group)
    }
  }
}
