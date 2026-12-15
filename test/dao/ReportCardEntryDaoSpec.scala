package dao

import java.util.UUID

import base.DateGenerator
import base.PostgresDbSpec
import database._

class ReportCardEntryDaoSpec extends PostgresDbSpec with DateGenerator {

  import scala.util.Random.shuffle

  import AbstractDaoSpec._
  import profile.api._
  import utils.date.DateTimeOps.LocalDateConverter
  import utils.date.DateTimeOps.LocalTimeConverter

  private val dao = app.injector.instanceOf(classOf[ReportCardEntryDao])

  private val labs = populateLabworks(5)(semesters.take(3), courses.take(3), degrees.take(3))

  protected override def beforeEach(): Unit = {
    super.beforeEach()

    runAsyncSequence(TableQuery[AnnotationTable].delete, dao.rescheduledQuery.delete, dao.tableQuery.delete)
  }

  "A ReportCardEntryDaoSpec" should {

    "count valid annotations across all cards of the same student and labwork" in {
      val entryService = app.injector.instanceOf(classOf[service.ReportCardEntryService])

      def card(student: UserDb, lab: LabworkDb, index: Int) =
        ReportCardEntryDb(
          student.id,
          lab.id,
          "",
          randomLocalDate.sqlDate,
          randomLocalTime.sqlTime,
          randomLocalTime.sqlTime,
          randomRoom.id,
          Set.empty,
          index
        )

      val first        = card(students.head, labs.head, 0)
      val second       = card(students.head, labs.head, 1)
      val otherLab     = card(students.head, labs(1), 0)
      val otherStudent = card(students(1), labs.head, 0)
      val reschedule   = ReportCardRescheduledDb(first.id, first.date, first.start, first.end, first.room)
      val group        = GroupDb("A", first.labwork, Set.empty)
      val slot         = ScheduleEntryDb(first.labwork, first.start, first.end, first.date, first.room, Set.empty, group.id)
      val notes        = List(first, second, otherLab).map(c => AnnotationDb(c.id, employees.head.id, "note"))
      val invalid      = AnnotationDb(first.id, employees(1).id, "old", invalidated = Some(first.lastModified))
      runAsyncSequence(
        dao.tableQuery.forceInsertAll(List(first, second, otherLab, otherStudent)),
        dao.rescheduledQuery.forceInsert(reschedule),
        TableQuery[GroupTable].forceInsert(group),
        TableQuery[ScheduleEntryTable].forceInsert(slot),
        TableQuery[AnnotationTable].forceInsertAll(invalid :: notes)
      )

      // No group membership: the entry matches this slot only through its reschedule.
      val bySlot = List(ReportCardEntryDao.scheduleEntryFilter(slot.id))
      async(entryService.withAnnotationCountAndReschedulesInLabwork(bySlot, atomic = true, None)) { rows =>
        rows.map((card, count, _) => card.id -> count) shouldBe Seq(first.id -> 2)
      }

      for (atomic <- List(true, false)) {
        async(
          entryService.withAnnotationCountAndReschedulesInLabwork(List(ReportCardEntryDao.indexFilter(0)), atomic, None)
        ) { rows =>
          rows.map((card, count, _) => card.id -> count).toMap shouldBe Map(
            first.id        -> 2,
            otherLab.id     -> 1,
            otherStudent.id -> 0
          )
          rows.flatMap(_._3.map(_.id)) shouldBe Seq(reschedule.id)
        }
      }
    }

    "return email addresses of attendees in given labwork" in {
      val entries = for {
        l <- labs
        s <- shuffle(students).take(20)
      } yield ReportCardEntryDb(
        s.id,
        l.id,
        "",
        randomLocalDate.sqlDate,
        randomLocalTime.sqlTime,
        randomLocalTime.sqlTime,
        randomRoom.id,
        Set.empty
      )
      val labwork = labs(2).id

      async(dao.createMany(entries))(_ => ())
      async(dao.attendeeEmailAddressesOf(labwork)) { emails =>
        val s = entries.filter(_.labwork == labwork).map(_.student)
        emails should contain theSameElementsAs students.filter(u => s.contains(u.id)).map(_.email)
      }
      async(dao.attendeeEmailAddressesOf(UUID.randomUUID))(_ shouldBe empty)
    }

    "return number of students" in {
      val ls    = labs.take(2)
      val studs = List(students.take(20), students.slice(20, 40))

      def cards(students: List[List[UserDb]]) = {
        def go(labwork: UUID, student: UUID) =
          ReportCardEntryDb(
            student,
            labwork,
            "",
            randomLocalDate.sqlDate,
            randomLocalTime.sqlTime,
            randomLocalTime.sqlTime,
            randomRoom.id,
            Set.empty
          )

        students
          .zip(ls)
          .flatMap {
            case (user, lab) => user.map(u => go(lab.id, u.id))
          }
      }

      val reportCards = cards(studs)

      async(dao.createMany(reportCards))(_ => ())
      async(dao.numberOfStudents(ls.head.course, ls.head.id))(_ shouldBe 20)
      async(dao.numberOfStudents(ls(1).course, ls(1).id))(_ shouldBe 20)
    }
  }

  protected override def dependencies: profile.api.DBIOAction[Unit, profile.api.NoStream, Effect.Write] =
    DBIO.seq(
      TableQuery[DegreeTable].forceInsertAll(degrees),
      TableQuery[UserTable].forceInsertAll(employees ++ students),
      TableQuery[SemesterTable].forceInsertAll(semesters),
      TableQuery[RoomTable].forceInsertAll(rooms),
      TableQuery[CourseTable].forceInsertAll(courses),
      TableQuery[LabworkTable].forceInsertAll(labs)
    )
}
