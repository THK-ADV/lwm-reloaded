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
  private val service                               = new ScheduleServiceImpl(3, 5, 2)
  private def hour(h: Int)                          = LocalTime.of(h, 0)
  private def slot(day: Int, h: Int)                = TimetableEntry(Set.empty, room, day, hour(h), hour(h + 1))
  private def assignment(index: Int, duration: Int) =
    AssignmentEntry(lab, index, "", Set.empty, duration, UUID.randomUUID())

  "Schedule generation" should {
    "skip blocked appointments and duration gaps across weeks" in {
      val slots              = Vector(slot(3, 10), slot(1, 10), slot(1, 9))
      val blocks             = Vector(Blacklist("", monday, hour(9), hour(10), true))
      val assignments        = Vector(assignment(1, 2), assignment(0, 3), assignment(2, 1))
      val (best, generation) =
        service.generate(lab, slots, monday, blocks, Vector(group), assignments, Vector.empty)
      generation shouldBe 0
      best.evaluate.value shouldBe 0
      best.elem.entries.map(e => (e.date, e.start)) shouldBe Vector(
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
      val result = service.evaluation(Vector(rivals), 2)(schedule)
      result.value shouldBe 4
      result.err.map(_.entry.start) shouldBe List(hour(10), hour(9))
      result.err.map(_.members) shouldBe List(Vector(student), Vector(student))
      service.evaluation(Vector(rivals), 1)(schedule).value shouldBe 2004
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
        g = Some(3)
      )
      generation shouldBe 3
      best.evaluate.value shouldBe 1
      best.elem.entries.map(_.group) shouldBe Vector(group)
    }
  }
}
