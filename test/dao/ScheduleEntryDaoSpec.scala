package dao

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.global

import base.PostgresDbSpec
import database._
import database.helper.UserStatus.EmployeeStatus
import database.helper.UserStatus.StudentStatus
import models.genesis.RivalEntry
import utils.date.DateTimeOps._

final class ScheduleEntryDaoSpec extends PostgresDbSpec {

  import profile.api._

  private val dao = app.injector.instanceOf(classOf[ScheduleEntryDao])

  private val day       = LocalDate.of(2026, 3, 28)
  private val lecturer  = UserDb("lecturer", "", "", "", EmployeeStatus, None, None)
  private val applicant = UserDb("applicant", "", "", "", StudentStatus, None, None)
  private val stranger  = UserDb("stranger", "", "", "", StudentStatus, None, None)
  private val room      = RoomDb("", "", 1)
  private val semesters = List("s1", "s2").map(l => SemesterDb(l, l, day.sqlDate, day.sqlDate, day.sqlDate))
  private val degrees   = List("d1", "d2").map(l => DegreeDb(l, l))
  private val courses   = List(1, 1, 2).map(CourseDb("", "", "", lecturer.id, _))

  private val labwork                = LabworkDb("own", "", semesters.head.id, courses.head.id, degrees.head.id)
  private def another(label: String) = labwork.copy(label = label, id = UUID.randomUUID)
  private val labworks               = List(
    labwork,
    another("same course"),
    another("same semester index").copy(course = courses(1).id),
    another("other semester index").copy(course = courses(2).id),
    another("other semester").copy(semester = semesters(1).id),
    another("other degree").copy(degree = degrees(1).id)
  )

  /** Both students attend an appointment of every labwork, each on its own day. The stranger has one more. */
  private val groups  = (labworks :+ labworks(1)).map(l => GroupDb("", l.id, Set(applicant.id, stranger.id)))
  private val entries = groups.zipWithIndex.map {
    case (g, i) =>
      val (start, end) = (LocalTime.of(8, 0).sqlTime, LocalTime.of(9, 30).sqlTime)
      ScheduleEntryDb(g.labwork, start, end, day.plusDays(i).sqlDate, room.id, Set.empty, g.id)
  }
  private val members = groups.flatMap(g => g.members.map(GroupMembership(g.id, _))).filterNot { m =>
    m.group == groups.last.id && m.student == applicant.id
  }

  "The rivals of a labwork" should {
    "be appointments of its applicants in the same semester and degree, with those applicants only" in {
      def rivals(sameSemesterIndex: Boolean) =
        dao.rivalsOf(labwork.id, sameSemesterIndex).map(_.sortBy(_.date.toEpochDay))
      def rival(i: Int) = RivalEntry(day.plusDays(i), LocalTime.of(8, 0), LocalTime.of(9, 30), Set(applicant.id))

      async(rivals(sameSemesterIndex = true))(_ shouldBe Vector(rival(1), rival(2)))
      async(rivals(sameSemesterIndex = false))(_ shouldBe Vector(rival(1), rival(2), rival(3)))
    }
  }

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(
      TableQuery[UserTable] ++= List(lecturer, applicant, stranger),
      TableQuery[SemesterTable] ++= semesters,
      TableQuery[DegreeTable] ++= degrees,
      TableQuery[CourseTable] ++= courses,
      TableQuery[LabworkTable] ++= labworks,
      TableQuery[LabworkApplicationTable] += LabworkApplicationDb(labwork.id, applicant.id, Set.empty),
      TableQuery[RoomTable] += room,
      TableQuery[GroupTable] ++= groups,
      TableQuery[GroupMembershipTable] ++= members,
      TableQuery[ScheduleEntryTable] ++= entries
    )
}
