package dao

import java.time.LocalDate
import java.time.LocalTime

import database._
import database.helper.UserStatus._
import play.api.libs.json.Json
import security.LWMRole
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._

/** Plain rows for specs that only need some. Everything is derived from the index, so a failure can be repeated. */
object AbstractDaoSpec {

  private val day = LocalDate.of(2026, 3, 2)
  LocalTime.of(8, 0)

  private def pick[A](rows: List[A], i: Int): A = rows(i % rows.size)

  def populateDegrees(amount: Int) = List.tabulate(amount)(i => DegreeDb(s"$i", s"$i"))

  def populateEmployees(amount: Int, prefix: String = "employee-") =
    List.tabulate(amount)(i => UserDb(s"$prefix$i", s"$i", s"$i", s"$i", EmployeeStatus, None, None))

  def populateStudents(amount: Int, prefix: String = "student-")(degrees: List[DegreeDb]) =
    List.tabulate(amount) { i =>
      UserDb(s"$prefix$i", s"$i", s"$i", s"$i@th-koeln.de", StudentStatus, Some(s"$i"), Some(pick(degrees, i).id))
    }

  def populateSemester(amount: Int) =
    List.tabulate(amount) { i =>
      val first = day.plusMonths(6 * i)
      SemesterDb(s"$i", s"$i", first.sqlDate, first.plusMonths(6).minusDays(1).sqlDate, first.plusMonths(5).sqlDate)
    }

  def populateCourses(amount: Int)(lecturers: List[UserDb])(semesterIndex: Int => Int) =
    List.tabulate(amount)(i => CourseDb(s"$i", s"$i", s"$i", pick(lecturers, i).id, semesterIndex(i)))

  def populateLabworks(amount: Int)(semesters: List[SemesterDb], courses: List[CourseDb], degrees: List[DegreeDb]) =
    List.tabulate(amount)(i => LabworkDb(s"$i", s"$i", pick(semesters, i).id, pick(courses, i).id, pick(degrees, i).id))

  val roles     = LWMRole.all.map(r => RoleDb(r.label))
  val rooms     = List.tabulate(10)(i => RoomDb(s"$i", s"$i", i))
  val degrees   = populateDegrees(10)
  val employees = populateEmployees(10)
  val students  = populateStudents(100)(degrees)
  val semesters = populateSemester(10)
  val courses   = populateCourses(10)(employees)(_ % 6)
  val labworks  = populateLabworks(20)(semesters, courses, degrees)

  /** The labworks with everything they refer to. */
  def labworkData(labworks: List[LabworkDb] = labworks, students: List[UserDb] = students) =
    DBIO.seq(
      TableQuery[DegreeTable] ++= degrees,
      TableQuery[UserTable] ++= employees ++ students,
      TableQuery[SemesterTable] ++= semesters,
      TableQuery[CourseTable] ++= courses,
      TableQuery[RoomTable] ++= rooms,
      TableQuery[LabworkTable] ++= labworks
    )

  /** Removes everything that belongs to a labwork. */
  def resetLabworks(labworks: List[LabworkDb] = labworks) =
    DBIO.seq(TableQuery[LabworkTable].delete, TableQuery[LabworkTable] ++= labworks)

  /** A card without entry types. */
  def cardOf(
      student: UserDb,
      labwork: LabworkDb,
      index: Int = 0,
      date: LocalDate = LocalDate.of(2026, 10, 1),
      hour: Int = 8
  ) =
    ReportCardEntryDb(
      student.id,
      labwork.id,
      s"Aufgabe ${index + 1}",
      date.sqlDate,
      LocalTime.of(hour, 0).sqlTime,
      LocalTime.of(hour + 1, 0).sqlTime,
      rooms.head.id,
      index
    )

  def personJson(u: UserDb) =
    Json.obj("id" -> u.id, "campusId" -> u.campusId, "lastname" -> u.lastname, "firstname" -> u.firstname)
}
