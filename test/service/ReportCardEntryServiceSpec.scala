package service

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import base.DateGenerator
import base.TestBaseDefinition
import models._
import org.scalatest.wordspec.AnyWordSpec

final class ReportCardEntryServiceSpec extends AnyWordSpec with TestBaseDefinition with DateGenerator {

  import service.ReportCardEntryService._

  "A ReportCardEntryServiceSpec" should {

    "not generate report card entries if schedule and/or assignment entries are empty" in {
      val entries = generateReportCardEntries(List.empty, List.empty)

      entries.failure.exception.getMessage
        .contains("can't generate") shouldBe true
    }

    "not generate report card entries if schedule entries can't cover assignment entries" in {
      val scheduleEntries = List(
        scheduleEntry(9, 10, 2019, 1, 1, Group("", UUID.randomUUID(), uuids(2)))
      )
      val assignments = assignmentEntries(3)
      val entries     = generateReportCardEntries(
        toAtom(scheduleEntries, UUID.randomUUID),
        assignments
      )

      entries.failure.exception.getMessage
        .contains("can't distribute") shouldBe true
    }

    "generate report card entries using a schedule and assignment entries" in {
      val labwork = UUID.randomUUID
      val grpA    = Group("A", labwork, uuids(5))
      val grpB    = Group("B", labwork, uuids(5))
      val grpC    = Group("C", labwork, uuids(3))
      val grpD    = Group("D", labwork, uuids(3))
      val grpE    = Group("E", labwork, uuids(2))
      val grpF    = Group("F", labwork, uuids(4))

      val scheduleEntries = List(
        scheduleEntry(9, 10, 2019, 1, 1, grpA),
        scheduleEntry(10, 11, 2019, 1, 1, grpB),
        scheduleEntry(11, 12, 2019, 1, 1, grpC),
        scheduleEntry(9, 10, 2019, 1, 2, grpD),
        scheduleEntry(10, 11, 2019, 1, 2, grpE),
        scheduleEntry(9, 11, 2019, 1, 3, grpF),
        scheduleEntry(9, 10, 2019, 2, 1, grpA),
        scheduleEntry(10, 11, 2019, 2, 1, grpB),
        scheduleEntry(11, 12, 2019, 2, 1, grpC),
        scheduleEntry(9, 10, 2019, 2, 2, grpD),
        scheduleEntry(10, 11, 2019, 2, 2, grpE),
        scheduleEntry(9, 11, 2019, 2, 3, grpF),
        scheduleEntry(8, 10, 2019, 3, 1, grpA),
        scheduleEntry(10, 11, 2019, 3, 1, grpB),
        scheduleEntry(11, 12, 2019, 3, 1, grpC),
        scheduleEntry(9, 10, 2019, 3, 2, grpD),
        scheduleEntry(10, 11, 2019, 3, 2, grpE),
        scheduleEntry(9, 11, 2019, 3, 3, grpF)
      )

      val assignments       = assignmentEntries(3)
      val reportCardEntries = generateReportCardEntries(
        toAtom(scheduleEntries, labwork),
        assignments
      ).success.value
      val students = 5 + 5 + 3 + 3 + 2 + 4

      reportCardEntries.size shouldBe students * assignments.size
      reportCardEntries
        .groupBy(_.student)
        .foreach(_._2.size == assignments.size shouldBe true)

      val appointmentsGrpA = reportCardEntries
        .filter(_.student == grpA.members.head)
        .map(e => (e.assignmentIndex, e.date, e.start, e.end))

      appointmentsGrpA shouldBe List(
        (0, localDate(2019, 1, 1), localTime(9), localTime(10)),
        (1, localDate(2019, 2, 1), localTime(9), localTime(10)),
        (2, localDate(2019, 3, 1), localTime(8), localTime(10))
      )

      val appointmentsGrpD = reportCardEntries
        .filter(_.student == grpD.members.head)
        .map(e => (e.assignmentIndex, e.date, e.start, e.end))

      appointmentsGrpD shouldBe List(
        (0, localDate(2019, 1, 2), localTime(9), localTime(10)),
        (1, localDate(2019, 2, 2), localTime(9), localTime(10)),
        (2, localDate(2019, 3, 2), localTime(9), localTime(10))
      )
    }

    "preserve student order and assign chronologically across group changes" in {
      val labwork                        = UUID.randomUUID()
      val first                          = UUID.randomUUID()
      val second                         = UUID.randomUUID()
      def slot(day: Int, members: UUID*) =
        scheduleEntry(9, 10, 2019, 1, day, Group(day.toString, labwork, members.toSet))
      val entries = List(slot(4, first), slot(3, second), slot(2, first, second), slot(1))
      val cards   = generateReportCardEntries(toAtom(entries, labwork), assignmentEntries(2).reverse).success.value
      cards.map(c => (c.student, c.assignmentIndex, c.date.getDayOfMonth)) shouldBe
        Seq((first, 0, 2), (first, 1, 4), (second, 0, 2), (second, 1, 3))
    }

    "lift reportCardEntries by increasing assignmentIndex" in {
      def isSame(x: ReportCardEntry, index: Int, label: String) =
        x.label == label && x.assignmentIndex == index

      val student = UUID.randomUUID
      val labwork = UUID.randomUUID

      val descs = List(
        ReportCardEntryDescription(
          "1",
          LocalDate.now,
          LocalTime.now,
          LocalTime.now,
          UUID.randomUUID,
          Set("1")
        ),
        ReportCardEntryDescription(
          "2",
          LocalDate.now,
          LocalTime.now,
          LocalTime.now,
          UUID.randomUUID,
          Set("2")
        ),
        ReportCardEntryDescription(
          "3",
          LocalDate.now,
          LocalTime.now,
          LocalTime.now,
          UUID.randomUUID,
          Set("3")
        )
      )

      val res = liftDescriptions(descs, student, labwork, 1)

      res.size shouldBe 3
      res.forall(_.student == student) shouldBe true
      res.forall(_.labwork == labwork) shouldBe true

      val sorted = res.sortBy(_.assignmentIndex)
      isSame(sorted(0), 2, "1") shouldBe true
      isSame(sorted(1), 3, "2") shouldBe true
      isSame(sorted(2), 4, "3") shouldBe true
    }
  }

  private case class Slot(start: LocalTime, end: LocalTime, date: LocalDate, room: UUID, group: Group)

  private def scheduleEntry(
      start: Int,
      end: Int,
      year: Int,
      month: Int,
      day: Int,
      grp: Group
  ): Slot =
    Slot(
      localTime(start),
      localTime(end),
      localDate(year, month, day),
      UUID.randomUUID,
      grp
    )

  private def toAtom(
      xs: List[Slot],
      labwork: UUID
  ): List[ScheduleEntryAtom] = {
    val semester = Semester(
      "",
      "",
      LocalDate.now,
      LocalDate.now,
      LocalDate.now,
      UUID.randomUUID
    )
    val user   = Employee("", "", "", "", "", UUID.randomUUID)
    val course = CourseAtom("", "", "", user, 1, UUID.randomUUID)
    val degree = Degree("", "", UUID.randomUUID)
    val atom   = LabworkAtom(
      "",
      "",
      semester,
      course,
      degree,
      subscribable = false,
      published = false,
      UUID.randomUUID
    )

    xs.map(x =>
      ScheduleEntryAtom(
        atom,
        x.start,
        x.end,
        x.date,
        Room("", "", 1, x.room),
        Set.empty,
        x.group,
        UUID.randomUUID
      )
    )
  }

  private def uuids(n: Int) = (0 until n).map(_ => UUID.randomUUID).toSet

  private def assignmentEntries(n: Int): List[AssignmentEntry] = {
    val labwork = UUID.randomUUID

    (0 until n)
      .map(i =>
        AssignmentEntry(
          labwork,
          i,
          i.toString,
          assignmentEntryTypes(),
          1,
          UUID.randomUUID
        )
      )
      .toList
  }

  private def assignmentEntryTypes(): Set[AssignmentEntryType] = {
    import scala.util.Random.nextInt
    AssignmentEntryType.all.take(1 + nextInt(AssignmentEntryType.all.size - 1))
  }
}
