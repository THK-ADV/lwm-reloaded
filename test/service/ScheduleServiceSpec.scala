package service

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import scala.collection.immutable.BitSet

import base.TestBaseDefinition
import models.genesis._
import models.helper.TimetableDateEntry
import models.helper.TimetablePlan
import models.TimetableEntry
import org.scalatest.wordspec.AnyWordSpec
import play.api.libs.json.Json
import service.ScheduleService.Team
import utils.date.DateTimeOps.Interval

final class ScheduleServiceSpec extends AnyWordSpec with TestBaseDefinition {
  private val monday                                 = LocalDate.of(2026, 1, 5)
  private val lab                                    = UUID.randomUUID()
  private val room                                   = UUID.randomUUID()
  private val student                                = UUID.randomUUID()
  private val group                                  = PlannedGroup("A", Set(student))
  private val service                                = new ScheduleService(3, 5, 2)
  private def hour(h: Int)                           = LocalTime.of(h, 0)
  private def slot(day: Int, h: Int)                 = TimetableEntry(Set.empty, room, day, hour(h), hour(h + 1))
  private def rival(from: Int, to: Int, who: UUID*)  = RivalEntry(monday, hour(from), hour(to), who.toSet)
  private def plan(entries: TimetableEntry*)         = TimetablePlan(monday, entries.toVector, Vector.empty)
  private def students(n: Int)                       = Vector.fill(n)(UUID.randomUUID())
  private def membersOf(preview: SchedulePreview)    = preview.plan.groups.map(_.members)
  private def rotationOf(p: SchedulePlan, size: Int) = p.entries.map(_.group).grouped(size).toVector

  "Schedule generation" should {
    "align weekdays to the start week and wrap indices after Sunday" in {
      val timetable = plan(slot(7, 9), slot(8, 10), slot(1, 9)).copy(start = monday.plusDays(3))
      val dates     = TimetableService.appointments(timetable, Vector(1), 3)
      dates.map(_.date) shouldBe Vector(monday, monday, monday.plusDays(6))
    }

    "refuse a timetable without entries instead of searching forever" in {
      an[IllegalArgumentException] should be thrownBy TimetableService.appointments(plan(), Vector(1), 1)
    }

    "skip blocked appointments and duration gaps across weeks" in {
      val timetable = plan(slot(3, 10), slot(1, 10), slot(1, 9))
        .copy(blocked = Vector(Interval(monday, hour(9), hour(10))))
      val preview = service.generate(lab, timetable, Vector(group), Vector(3, 2, 1), Vector.empty)
      preview.fitness shouldBe 0
      preview.conflicts shouldBe empty
      preview.plan.entries.map(e => (e.date, e.start)) shouldBe Vector(
        (monday, hour(10)),
        (monday.plusWeeks(1), hour(9)),
        (monday.plusWeeks(1), hour(10))
      )
    }

    "score every overlapping slot of a competitor and retain conflict order" in {
      val slots = Vector(9, 10).map(h => TimetableDateEntry(monday, hour(h), hour(h + 1), room, Set.empty))
      val tue   = rival(9, 11, student).copy(date = monday.plusDays(1))
      val score =
        service.evaluator(slots, Vector(rival(9, 11, student), rival(10, 11, student), tue), Map(student -> 0))
      val result = score(Vector(Team(0, BitSet(0))))
      result.errors.map(c => (c.slot, c.members)) shouldBe Vector((1, BitSet(0)), (1, BitSet(0)), (0, BitSet(0)))
      result.score shouldBe 9
    }

    "find a conflict in the second of two parallel appointments" in {
      val slots = Vector.fill(2)(TimetableDateEntry(monday, hour(9), hour(10), room, Set.empty))
      val score = service.evaluator(slots, Vector(rival(9, 10, student)), Map(student -> 0))
      score(Vector(Team(0, BitSet.empty), Team(1, BitSet(0)))).errors.map(_.slot) shouldBe Vector(1)
    }

    "preserve group membership and appointment counts through repeated conflicts" in {
      val groups  = Vector.tabulate(4)(i => PlannedGroup(i.toString, students(3).toSet))
      val all     = groups.flatMap(_.members)
      val slots   = Vector.tabulate(4)(i => slot(1, 9 + i))
      val rivals  = Vector.tabulate(4)(i => rival(9 + i, 10 + i, all*))
      val preview = service.generate(lab, plan(slots*), groups, Vector(1, 1), rivals)

      preview.fitness shouldBe 5
      preview.conflicts.map(_.members.size) shouldBe Vector.fill(4)(3)
      val rounds = rotationOf(preview.plan, groups.size)
      rounds.size shouldBe 2
      rounds.head shouldBe rounds.last
      rounds.head should contain theSameElementsAs groups.map(_.id)
      preview.plan.groups.map(g => g.id -> g.label) should contain theSameElementsAs groups.map(g => g.id -> g.label)
      membersOf(preview).map(_.size) shouldBe Vector.fill(4)(3)
      membersOf(preview).flatten should contain theSameElementsAs all
    }

    "separate students who can not attend the same appointment" in {
      // One of them is busy in every appointment, so only an exchange of members helps.
      val Vector(a, b, c, d) = students(4): @unchecked
      val groups             = Vector(PlannedGroup("A", Set(a, b)), PlannedGroup("B", Set(c, d)))
      val rivals             = Vector(rival(9, 10, a), rival(10, 11, b))
      val preview            = new ScheduleService(20, 1000, 10)
        .generate(lab, plan(slot(1, 9), slot(1, 10)), groups, Vector(1), rivals)

      preview.conflicts shouldBe empty
      val members = preview.plan.groups.map(g => g.id -> g.members).toMap
      val entries = preview.plan.entries
      members(entries(0).group) should contain(b)
      members(entries(1).group) should contain(a)
    }

    "keep every group together across rounds when no conflict can be resolved" in {
      val rivals  = Vector(rival(9, 10, student))
      val preview = service.generate(lab, plan(slot(1, 9)), Vector(group), Vector(1), rivals)
      preview.fitness shouldBe 5
      preview.conflicts shouldBe Vector(Conflict(monday, hour(9), hour(10), "A", Vector(student)))
      preview.plan.groups shouldBe Vector(group)
    }

    "return a plan that can be sent back" in {
      val preview = service.generate(lab, plan(slot(1, 9)), Vector(group), Vector(1), Vector.empty)
      (Json.toJson(preview) \ "plan").as[SchedulePlan] shouldBe preview.plan
    }
  }
}
