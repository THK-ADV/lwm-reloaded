package dao

import java.util.UUID

import base.PostgresDbSpec
import database._
import models.AssignmentEntryType

final class ReportCardEntryTypeDaoSpec extends PostgresDbSpec {

  import AbstractDaoSpec._
  import profile.api._

  private val dao   = app.injector.instanceOf(classOf[ReportCardEntryTypeDao])
  private val types = TableQuery[ReportCardEntryTypeTable]

  "A ReportCardEntryTypeDao" should {
    val labwork  = labworks.head
    val other    = labworks.find(_.course != labwork.course).get
    val date     = java.sql.Date.valueOf("2026-10-01")
    val time     = java.sql.Time.valueOf("08:00:00")
    val testat   = AssignmentEntryType.Certificate.entryType
    val bonus    = AssignmentEntryType.Bonus.entryType
    val exercise = AssignmentEntryDb(labwork.id, 0, "Aufgabe 1", 1)

    def card(student: UserDb, labwork: LabworkDb, index: Int) =
      ReportCardEntryDb(
        student.id,
        labwork.id,
        s"Aufgabe ${index + 1}",
        date,
        time,
        time,
        rooms.head.id,
        index
      )

    def reset(cards: List[ReportCardEntryDb], entryTypes: List[ReportCardEntryTypeDb]) =
      runAsyncSequence(
        types.delete,
        TableQuery[ReportCardEntryTable].delete,
        TableQuery[AssignmentEntryTable].delete,
        TableQuery[AssignmentEntryTable].forceInsert(exercise),
        TableQuery[ReportCardEntryTable].forceInsertAll(cards),
        types.forceInsertAll(entryTypes)
      )

    def values(entryTypes: ReportCardEntryTypeDb*)(expected: (Option[Boolean], Int)*) =
      runAsync(types.result) { updated =>
        val byId = updated.map(t => t.id -> (t.bool, t.int)).toMap
        entryTypes.map(t => byId(t.id)) shouldBe expected
      }

    "grade an entry type of the course, including a reset" in {
      val entry  = card(students.head, labwork, 0)
      val graded = ReportCardEntryTypeDb(entry.id, testat, Some(true), 3)
      reset(List(entry), List(graded))

      async(dao.updateFields(other.course, graded.id, employees.head.id, Some(false), 5))(_ shouldBe 0)
      async(dao.updateFields(labwork.course, UUID.randomUUID, employees.head.id, None, 5))(_ shouldBe 0)
      values(graded)(Some(true) -> 3)
      async(dao.updateFields(labwork.course, graded.id, employees.head.id, Some(false), 5))(_ shouldBe 1)
      values(graded)(Some(false) -> 5)
      async(dao.updateFields(labwork.course, graded.id, employees.head.id, None, 0))(_ shouldBe 1)
      values(graded)(None -> 0)
    }

    "grade the cards which the given students have for an assignment" in {
      val graded       = card(students.head, labwork, 0)
      val nextExercise = card(students.head, labwork, 1)
      val notSelected  = card(students(1), labwork, 0)
      val otherLabwork = card(students.head, other, 0)
      val cards        = List(graded, nextExercise, notSelected, otherLabwork)
      val testats      = cards.map(c => ReportCardEntryTypeDb(c.id, testat))
      val points       = ReportCardEntryTypeDb(graded.id, bonus, None, 1)
      reset(cards, points :: testats)

      def update(course: UUID, entryType: String, bool: Option[Boolean], int: Option[Int]) =
        dao.updateMany(course, labwork.id, List(students.head.id, students(2).id), exercise.id, entryType, bool, int)

      async(update(other.course, testat, Some(true), None))(_ shouldBe 0)
      async(update(labwork.course, testat, Some(true), None))(_ shouldBe 1)
      async(update(labwork.course, bonus, None, Some(7)))(_ shouldBe 1)
      values(points :: testats*)(
        None       -> 7,
        Some(true) -> 0,
        None       -> 0,
        None       -> 0,
        None       -> 0
      )
    }
  }

  protected override def dependencies =
    DBIO.seq(
      TableQuery[DegreeTable].forceInsertAll(degrees),
      TableQuery[UserTable].forceInsertAll(employees ++ students),
      TableQuery[SemesterTable].forceInsertAll(semesters),
      TableQuery[CourseTable].forceInsertAll(courses),
      TableQuery[LabworkTable].forceInsertAll(labworks),
      TableQuery[RoomTable].forceInsertAll(rooms)
    )
}
