package dao

import java.sql.Date
import java.sql.Time
import java.time.LocalDate
import java.util.UUID

import scala.concurrent.ExecutionContext

import base.PostgresDbSpec
import base.TestBaseDefinition
import database._
import database.helper.UserStatus
import models.genesis.RivalEntry
import slick.dbio.Effect.Write
import utils.date.DateTimeOps._

final class ScheduleEntryDaoSpec extends PostgresDbSpec with TestBaseDefinition {

  import profile.api._

  implicit val ctx: ExecutionContext =
    app.injector.instanceOf(classOf[ExecutionContext])

  val dao        = app.injector.instanceOf(classOf[ScheduleEntryDao])
  val labworkDao = app.injector.instanceOf(classOf[LabworkDao])

  protected override def beforeEach(): Unit = {
    super.beforeEach()
    clearTables()
    runAsyncSequence(TableQuery[UserTable].forceInsertAll(List(student, stranger)))
  }

  private def user(status: UserStatus) = UserDb(UUID.randomUUID.toString, "", "", "", status, None, None)

  private val student  = user(UserStatus.StudentStatus)
  private val stranger = user(UserStatus.StudentStatus)

  "A ScheduleEntryDaoSpec" should {

    "return only the applicants of the labwork" in {
      val labwork = populateLabwork
      val rival   = populateScheduleEntry(createCopy(labwork).id, Set(student.id, stranger.id))
      populateScheduleEntry(createCopy(labwork).id, Set(stranger.id))

      async(dao.rivalsOf(labwork.id, sameSemesterIndex = true))(
        _ shouldBe Vector(asRival(rival).copy(members = Set(student.id)))
      )
    }

    "return empty competitive entries if given labwork is the only one" in {
      val labwork = populateLabwork
      populateScheduleEntry(labwork.id)

      val result = dao.rivalsOf(labwork.id, sameSemesterIndex = true)

      async(result)(_ shouldBe empty)
    }

    "return empty competitive entries if given labwork is the only valid one" in {
      val labwork1 = populateLabwork
      val labwork2 = populateLabwork
      populateScheduleEntry(labwork1.id)
      populateScheduleEntry(labwork2.id)

      val result = for {
        _     <- labworkDao.delete(labwork2.id)
        comps <- dao.rivalsOf(labwork1.id, sameSemesterIndex = true)
      } yield comps

      async(result)(_ shouldBe empty)
    }

    "return empty competitive entries if those are deleted" in {
      val labwork1 = populateLabwork
      val labwork2 = populateLabwork
      populateScheduleEntry(labwork1.id)
      val scheduleEntries = populateScheduleEntry(labwork2.id)

      val result = for {
        _     <- dao.transaction(dao.rows.filter(_.id === scheduleEntries.id).delete)
        comps <- dao.rivalsOf(labwork1.id, sameSemesterIndex = true)
      } yield comps

      async(result)(_ shouldBe empty)
    }

    "return competitive entries of all labworks within a given course with the same semester index" in {
      val labwork1 = populateLabwork
      val labwork2 = createCopy(labwork1)
      val labwork3 = createCopy(labwork1)
      populateScheduleEntry(labwork1.id)
      val comp1 = List(populateScheduleEntry(labwork2.id))
      val comp2 = List(populateScheduleEntry(labwork3.id))

      val result = dao.rivalsOf(labwork1.id, sameSemesterIndex = true)

      async(result)(
        _ should contain theSameElementsAs (comp1 ::: comp2).map(asRival)
      )
    }

    "return competitive entries of all labworks within a given course with the same semester index as long as they are valid" in {
      val labwork1 = populateLabwork
      val labwork2 = createCopy(labwork1)
      val labwork3 = createCopy(labwork1)
      populateScheduleEntry(labwork1.id)
      List(populateScheduleEntry(labwork2.id))
      val comp2 = List(populateScheduleEntry(labwork3.id))

      val result = for {
        _     <- labworkDao.delete(labwork2.id)
        comps <- dao.rivalsOf(labwork1.id, sameSemesterIndex = true)
      } yield comps

      async(result)(
        _ should contain theSameElementsAs comp2.map(asRival)
      )
    }

    "return competitive entries of all courses with the same semester index" in {
      val labwork1 = populateLabwork

      val user1 =
        user(UserStatus.EmployeeStatus)
      val course1 = CourseDb("", "", "", user1.id, 2)
      val user2   =
        user(UserStatus.EmployeeStatus)
      val course2 = CourseDb("", "", "", user2.id, 1)
      val user3   =
        user(UserStatus.EmployeeStatus)
      val course3 = CourseDb("", "", "", user3.id, 1)

      val labwork2 = labwork1.copy(id = UUID.randomUUID, course = course1.id)
      val labwork3 = labwork1.copy(id = UUID.randomUUID, course = course2.id)
      val labwork4 = labwork1.copy(
        id = UUID.randomUUID,
        course = course3.id,
      )

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(user1, user2, user3)),
        TableQuery[CourseTable].forceInsertAll(List(course1, course2, course3)),
        TableQuery[LabworkTable].forceInsertAll(
          List(labwork2, labwork3, labwork4)
        )
      )

      populateScheduleEntry(labwork1.id)
      populateScheduleEntry(labwork2.id)
      val comp = List(populateScheduleEntry(labwork3.id))
      populateScheduleEntry(labwork4.id)
      runAsyncSequence(TableQuery[LabworkTable].filter(_.id === labwork4.id).delete)

      val result = dao.rivalsOf(labwork1.id, sameSemesterIndex = true)

      async(result)(
        _ should contain theSameElementsAs comp.map(asRival)
      )
    }

    "return competitive entries of all courses regardless of semester index" in {
      val labwork1 = populateLabwork

      val user1 =
        user(UserStatus.EmployeeStatus)
      val course1 = CourseDb("", "", "", user1.id, 2)
      val user2   =
        user(UserStatus.EmployeeStatus)
      val course2 = CourseDb("", "", "", user2.id, 5)
      val user3   =
        user(UserStatus.EmployeeStatus)
      val course3 = CourseDb("", "", "", user3.id, 8)
      val user4   =
        user(UserStatus.EmployeeStatus)
      val course4 = CourseDb("", "", "", user4.id, 8)

      val labwork2 = labwork1.copy(id = UUID.randomUUID, course = course1.id)
      val labwork3 = labwork1.copy(id = UUID.randomUUID, course = course2.id)
      val labwork4 = labwork1.copy(
        id = UUID.randomUUID,
        course = course3.id,
      )
      val labwork5 = labwork1.copy(id = UUID.randomUUID, course = course4.id)

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(user1, user2, user3, user4)),
        TableQuery[CourseTable].forceInsertAll(
          List(course1, course2, course3, course4)
        ),
        TableQuery[LabworkTable].forceInsertAll(
          List(labwork2, labwork3, labwork4, labwork5)
        )
      )

      populateScheduleEntry(labwork1.id)
      val comp1 = List(populateScheduleEntry(labwork2.id))
      val comp2 = List(populateScheduleEntry(labwork3.id))
      populateScheduleEntry(labwork4.id)
      runAsyncSequence(TableQuery[LabworkTable].filter(_.id === labwork4.id).delete)
      val comp3 = List(populateScheduleEntry(labwork5.id))

      val result = dao.rivalsOf(labwork1.id, sameSemesterIndex = false)

      async(result)(
        _ should contain theSameElementsAs (comp1 ::: comp2 ::: comp3).map(asRival)
      )
    }
  }

  private def createCopy(labwork: LabworkDb): LabworkDb = {
    val labwork2 = labwork.copy(id = UUID.randomUUID)
    runAsync(TableQuery[LabworkTable].forceInsert(labwork2))(_ => ())
    labwork2
  }

  private def asRival(entry: ScheduleEntryDb) =
    RivalEntry(entry.date.localDate, entry.start.localTime, entry.end.localTime, Set(student.id))

  private def populateLabwork: LabworkDb = {
    val semester = SemesterDb("", "", fakeDate, fakeDate, fakeDate)
    val lecturer = user(UserStatus.EmployeeStatus)
    val course   = CourseDb("", "", "", lecturer.id, 1)
    val degree   = DegreeDb("", "")
    val labwork  = LabworkDb("", "", semester.id, course.id, degree.id)

    runAsyncSequence(
      TableQuery[SemesterTable].forceInsert(semester),
      TableQuery[UserTable].forceInsert(lecturer),
      TableQuery[CourseTable].forceInsert(course),
      TableQuery[DegreeTable].forceInsert(degree),
      TableQuery[LabworkTable].forceInsert(labwork),
      TableQuery[LabworkApplicationTable].forceInsert(LabworkApplicationDb(labwork.id, student.id, Set.empty))
    )

    labwork
  }

  /** Every entry has its own date. */
  private def populateScheduleEntry(labwork: UUID, members: Set[UUID] = Set(student.id)): ScheduleEntryDb = {
    days += 1
    val room  = RoomDb("", "", 1)
    val group = GroupDb("", labwork, members)
    val date  = LocalDate.of(2026, 3, 28).plusDays(days).sqlDate
    val entry = ScheduleEntryDb(labwork, fakeTime, fakeTime, date, room.id, Set.empty, group.id)

    runAsyncSequence(
      TableQuery[RoomTable].forceInsert(room),
      TableQuery[GroupTable].forceInsert(group),
      TableQuery[GroupMembershipTable].forceInsertAll(members.map(GroupMembership(group.id, _))),
      TableQuery[ScheduleEntryTable].forceInsert(entry)
    )

    entry
  }

  private var days = 0L

  private def fakeTime: Time = new Time(0)

  private def fakeDate: Date = new Date(0)

  protected override def dependencies: DBIOAction[Unit, NoStream, Write] =
    DBIO.seq()
}
