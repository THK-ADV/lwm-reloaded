package dao

import java.util.UUID

import database._
import models.ReportCardEntryType
import slick.dbio.DBIO
import slick.dbio.Effect
import slick.jdbc.PostgresProfile.api._
import slick.lifted.TableQuery

final class ReportCardEntryTypeDaoSpec
    extends AbstractDaoSpec[ReportCardEntryTypeTable, ReportCardEntryTypeDb, ReportCardEntryType] {

  import scala.util.Random.nextBoolean
  import scala.util.Random.nextInt

  import AbstractDaoSpec._

  "A ReportCardEntryTypeDaoSpec also" should {
    val labwork  = labworks.head
    val other    = labworks.find(_.course != labwork.course).get
    val date     = java.sql.Date.valueOf("2026-10-01")
    val time     = java.sql.Time.valueOf("08:00:00")
    val testat   = ReportCardEntryType.Certificate.entryType
    val bonus    = ReportCardEntryType.Bonus.entryType
    val exercise = AssignmentEntryDb(labwork.id, 0, "Aufgabe 1", Set.empty, 1)

    def card(student: UserDb, labwork: LabworkDb, index: Int) =
      ReportCardEntryDb(
        student.id,
        labwork.id,
        s"Aufgabe ${index + 1}",
        date,
        time,
        time,
        rooms.head.id,
        Set.empty,
        index
      )

    def reset(cards: List[ReportCardEntryDb], types: List[ReportCardEntryTypeDb]) =
      runAsyncSequence(
        dao.tableQuery.delete,
        TableQuery[ReportCardEntryTable].delete,
        TableQuery[AssignmentEntryTable].delete,
        TableQuery[AssignmentEntryTable].forceInsert(exercise),
        TableQuery[ReportCardEntryTable].forceInsertAll(cards),
        dao.tableQuery.forceInsertAll(types)
      )

    def values(types: ReportCardEntryTypeDb*)(expected: (Option[Boolean], Int)*) =
      async(dao.getMany(types.map(_.id).toList)) { updated =>
        val byId = updated.map(t => t.id -> (t.bool, t.int)).toMap
        types.map(t => byId(t.id)) shouldBe expected
      }

    "grade an entry type of the course, including a reset" in {
      val entry  = card(students.head, labwork, 0)
      val graded = ReportCardEntryTypeDb(entry.id, testat, Some(true), 3)
      val stale  = ReportCardEntryTypeDb(entry.id, bonus, None, 3, invalidated = Some(entry.lastModified))
      reset(List(entry), List(graded, stale))

      async(dao.updateFields(other.course, graded.id, Some(false), 5))(_ shouldBe 0)
      async(dao.updateFields(labwork.course, stale.id, None, 5))(_ shouldBe 0)
      values(graded)(Some(true) -> 3)
      async(dao.updateFields(labwork.course, graded.id, Some(false), 5))(_ shouldBe 1)
      values(graded)(Some(false) -> 5)
      async(dao.updateFields(labwork.course, graded.id, None, 0))(_ shouldBe 1)
      values(graded)(None -> 0)
    }

    "grade the cards which the given students have for an assignment" in {
      val graded       = card(students.head, labwork, 0)
      val nextExercise = card(students.head, labwork, 1)
      val notSelected  = card(students(1), labwork, 0)
      val otherLabwork = card(students.head, other, 0)
      val removed      = card(students(2), labwork, 0).copy(invalidated = Some(graded.lastModified))
      val cards        = List(graded, nextExercise, notSelected, otherLabwork, removed)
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
        None       -> 0,
        None       -> 0
      )
    }
  }

  private val cards = populateReportCardEntries(5, 5)(labworks, students)

  protected override def name: String = "reportCardEntryType"

  protected override val dbEntity: ReportCardEntryTypeDb =
    ReportCardEntryTypeDb(cards.head.id, "entryType", Some(true), 10)

  protected override val invalidDuplicateOfDbEntity: ReportCardEntryTypeDb = dbEntity.copy(id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: ReportCardEntryTypeDb =
    dbEntity.copy(entryType = "new type", reportCardEntry = UUID.randomUUID())

  protected override val validUpdateOnDbEntity: ReportCardEntryTypeDb = dbEntity.copy(bool = Some(false), int = 3)

  protected override val dbEntities: List[ReportCardEntryTypeDb] = cards.tail.flatMap { card =>
    (0 until 5).map(i =>
      ReportCardEntryTypeDb(card.id, i.toString, if (nextBoolean()) Some(nextBoolean()) else None, nextInt(10))
    )
  }

  protected override val lwmAtom: ReportCardEntryType = dbEntity.toUniqueEntity

  protected override val dependencies: DBIOAction[Unit, NoStream, Effect.Write] = DBIO.seq(
    TableQuery[DegreeTable].forceInsertAll(degrees),
    TableQuery[UserTable].forceInsertAll(employees ++ students),
    TableQuery[SemesterTable].forceInsertAll(semesters),
    TableQuery[CourseTable].forceInsertAll(courses),
    TableQuery[LabworkTable].forceInsertAll(labworks),
    TableQuery[RoomTable].forceInsertAll(rooms),
    TableQuery[ReportCardEntryTable].forceInsertAll(cards)
  )

  protected override val dao: ReportCardEntryTypeDao = app.injector.instanceOf(classOf[ReportCardEntryTypeDao])
}
