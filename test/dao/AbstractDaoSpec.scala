package dao

import java.sql.Timestamp
import java.time.DayOfWeek
import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import base.PostgresDbSpec
import dao.helper.ModelAlreadyExists
import database._
import database.helper.UserStatus._
import models._
import play.api.libs.json.Json
import security.LWMRole
import slick.dbio.Effect.Write
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._

object AbstractDaoSpec {

  import scala.util.Random.nextBoolean
  import scala.util.Random.nextInt
  import scala.util.Random.shuffle

  // NOTE almost each population ignores business rules and can crash on abstractDao.exsistsQuery

  lazy val maxDegrees             = 10
  lazy val maxLabworks            = 20
  lazy val maxSemesters           = 10
  lazy val maxCourses             = 10
  lazy val maxRooms               = 10
  lazy val maxEmployees           = 10
  lazy val maxBlacklists          = 100
  lazy val maxTimetables          = 10
  lazy val maxStudents            = 100
  lazy val maxReportCardEntries   = 100
  lazy val maxAuthorities         = 10
  lazy val maxScheduleEntries     = 100
  lazy val maxGroups              = 4
  lazy val maxEvaluations         = 100
  lazy val maxLabworkApplications = 20

  def randomSemester = semesters(nextInt(maxSemesters))

  def randomCourse = courses(nextInt(maxCourses))

  def randomDegree = degrees(nextInt(maxDegrees))

  def randomLabwork = labworks(nextInt(maxDegrees))

  def randomRoom = rooms(nextInt(maxRooms))

  def randomEmployee = employees(nextInt(maxEmployees))

  def randomBlacklist = blacklists(nextInt(maxBlacklists))

  def randomStudent = students(nextInt(maxStudents))

  def randomRole = roles(nextInt(roles.length))

  def randomAuthority = authorities(nextInt(maxAuthorities))

  def randomGroup = groups(nextInt(maxGroups))

  def randomReportCardEntryTypes(reportCardEntry: UUID) =
    takeSomeOf(AssignmentEntryType.all).map(entryType => ReportCardEntryTypeDb(reportCardEntry, entryType.entryType))

  final def takeSomeOf[A](traversable: Iterable[A]) =
    if (traversable.isEmpty) traversable
    else traversable.take(nextInt(traversable.size - 1) + 1)

  final def takeOneOf[A](traversable: Iterable[A]) =
    shuffle(
      traversable
    ).head

  final def populateBlacklists(amount: Int) =
    (0 until amount).map { i =>
      val global = nextBoolean()

      val (date, start, end) = {
        val date = LocalDate.now.plusDays(i)

        if (global) {
          (date, Blacklist.startOfDay, Blacklist.endOfDay)
        } else {
          val start = LocalTime.now.withHour(nextInt(23))
          val end   = start.plusHours(1)
          (date, start, end)
        }
      }

      BlacklistDb(i.toString, date.sqlDate, start.sqlTime, end.sqlTime, global)
    }.toList

  final def populateLabworks(amount: Int)(
      semesters: List[SemesterDb],
      courses: List[CourseDb],
      degrees: List[DegreeDb]
  ) =
    (0 until amount).map { i =>
      LabworkDb(
        i.toString,
        i.toString,
        takeOneOf(semesters).id,
        takeOneOf(courses).id,
        takeOneOf(degrees).id
      )
    }.toList

  final def populateEmployees(amount: Int, prefix: String = "employee-") =
    (0 until amount).map { i =>
      UserDb(
        s"$prefix$i",
        i.toString,
        i.toString,
        i.toString,
        EmployeeStatus,
        None,
        None
      )
    }.toList

  final def populateStudents(amount: Int, prefix: String = "student-")(degrees: List[DegreeDb]) =
    (0 until amount).map { i =>
      UserDb(
        s"$prefix$i",
        i.toString,
        i.toString,
        s"$i@th-koeln.de",
        StudentStatus,
        Some(i.toString),
        Some(takeOneOf(degrees).id)
      )
    }.toList

  final def populateTimetables(amount: Int, numberOfEntries: Int)(
      users: List[UserDb],
      labworks: List[LabworkDb],
      blacklists: List[BlacklistDb]
  ) =
    (0 until amount).map { i =>
      val entries = (0 until numberOfEntries).map { j =>
        TimetableEntry(
          takeSomeOf(users).map(_.id).toSet,
          randomRoom.id,
          nextInt(5),
          LocalTime.now.plusHours(j).withNano(0),
          LocalTime.now.plusHours(j + 1).withNano(0)
        )
      }

      TimetableDb(
        labworks(i).id,
        entries.toSet,
        LocalDate.now.plusDays(i).sqlDate,
        takeSomeOf(blacklists).map(_.id).toSet
      )
    }.toList

  final def populateGroups(
      amountForEachLabwork: Int
  )(labworks: List[LabworkDb], students: List[UserDb]) = {
    (for {
      i <- 0 until amountForEachLabwork
      l <- labworks
    } yield GroupDb(
      i.toString + l.label,
      l.id,
      takeSomeOf(students).map(_.id).toSet
    )).toList
  }

  final def populateDegrees(amount: Int) =
    (0 until amount).map(i => DegreeDb(i.toString, i.toString)).toList

  final def populateCourses(
      amount: Int
  )(employees: List[UserDb])(semesterIndex: (Int) => Int) =
    (0 until amount)
      .zip(employees)
      .map {
        case (i, e) =>
          CourseDb(i.toString, i.toString, i.toString, e.id, semesterIndex(i))
      }
      .toList

  final def populateSemester(amount: Int) = {
    val template = LocalDate.now
      .`with`(DayOfWeek.MONDAY)
      .withMonth(9)
      .minusYears(5)
      .plusMonths(6)

    (0 until amount)
      .foldLeft((List.empty[SemesterDb], template)) {
        case ((list, t), i) =>
          val start = t.plusDays(1)
          val end   = start.plusMonths(6)
          val exam  = end.minusMonths(1)

          val current = SemesterDb(
            i.toString,
            i.toString,
            start.sqlDate,
            end.sqlDate,
            exam.sqlDate
          )
          (list.:+(current), end)
      }
      ._1
  }

  def populateScheduleEntry(amount: Int)(
      rooms: List[RoomDb],
      employees: List[UserDb],
      groups: List[GroupDb]
  ) = {
    (0 until amount).map { i =>
      val group = takeOneOf(groups)
      val date  = LocalDate.now.plusDays(i)
      val start = LocalTime.now.plusHours(i)
      val end   = start.plusHours(1)

      ScheduleEntryDb(
        group.labwork,
        start.sqlTime,
        end.sqlTime,
        date.sqlDate,
        takeOneOf(rooms).id,
        takeSomeOf(employees).map(_.id).toSet,
        group.id
      )
    }
  }.toList

  def populateReportCardEntries(
      amount: Int,
      numberOfEntries: Int
  )(labworks: List[LabworkDb], students: List[UserDb]) = {
    var index = 0 // in order to satisfy uniqueness

    (0 until amount).flatMap { _ =>
      val student = takeOneOf(students).id
      val labwork = takeOneOf(labworks).id
      val room    = randomRoom.id

      (0 until numberOfEntries).map { i =>
        val date  = LocalDate.now.plusDays(i)
        val start = LocalTime.now.plusHours(i)
        val end   = start.plusHours(1)

        index += 1
        ReportCardEntryDb(
          student,
          labwork,
          s"assignment $i",
          date.sqlDate,
          start.sqlTime,
          end.sqlTime,
          room,
          index
        )
      }
    }.toList
  }

  @scala.annotation.tailrec
  def randomStudent(avoiding: UUID, applicants: List[UserDb]): UUID = {
    if (applicants.forall(_.id == avoiding))
      avoiding
    else {
      val app = takeOneOf(applicants).id
      if (app == avoiding) randomStudent(avoiding, applicants) else app
    }
  }

  // does not care about business rules such as only one applicant per labwork
  def populateLabworkApplications(amount: Int, withFriends: Boolean)(
      labworks: List[LabworkDb],
      applicants: List[UserDb]
  ) =
    (0 until amount).map { _ =>
      val applicant = takeOneOf(applicants).id
      val friends   =
        if (withFriends) Set(randomStudent(applicant, applicants))
        else Set.empty[UUID]
      database.LabworkApplicationDb(takeOneOf(labworks).id, applicant, friends)
    }.toList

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

  lazy val semesters = populateSemester(maxSemesters)

  lazy val employees = populateEmployees(maxEmployees)

  lazy val courses = populateCourses(maxCourses)(employees)(_ % 6)

  lazy val degrees = populateDegrees(maxDegrees)

  lazy val authorities = (0 until maxAuthorities).map { i =>
    val role: RoleDb = roles((i * 3) % roles.length)
    AuthorityDb(employees(i % maxEmployees).id, role.id, None)
  }.toList

  lazy val roles = LWMRole.all.map(r => RoleDb(r.label))

  lazy val labworks = populateLabworks(maxLabworks)(semesters, courses, degrees)

  lazy val rooms =
    (0 until maxRooms).map(i => RoomDb(i.toString, i.toString, i)).toList

  lazy val blacklists = populateBlacklists(maxBlacklists)

  lazy val timetables = populateTimetables(maxTimetables, 6)(
    employees,
    labworks.drop(1),
    blacklists
  )

  lazy val students = populateStudents(maxStudents)(degrees)

  lazy val reportCardEntries =
    populateReportCardEntries(maxReportCardEntries, 8)(labworks, students)

  lazy val reportCardEntryTypes = reportCardEntries.flatMap(c => randomReportCardEntryTypes(c.id))

  lazy val groups = populateGroups(maxGroups)(
    labworks,
    students
  ) // remember to add groupMemberships also

  lazy val groupMemberships =
    groups.flatMap(g => g.members.map(m => GroupMembership(g.id, m)))

  lazy val scheduleEntries = populateScheduleEntry(maxScheduleEntries)(
    rooms,
    employees,
    groups
  )

  lazy val labworkApplications = populateLabworkApplications(
    maxLabworkApplications,
    withFriends = true
  )(labworks, students)
}

abstract class WriteDaoSpec[T <: Table[DbModel] & UniqueTable, DbModel <: UniqueDbEntity] extends PostgresDbSpec {

  protected val lastModified: Timestamp = {
    import java.time.LocalDateTime
    import utils.date.DateTimeOps.LocalDateTimeConverter

    LocalDateTime.now.timestamp
  }

  protected def dao: WriteDao[T, DbModel]

  protected def name: String

  protected def dbEntity: DbModel                   // dbEntity should not expand
  protected def invalidDuplicateOfDbEntity: DbModel // invalidDuplicateOfDbEntity should not expand
  protected def invalidUpdateOfDbEntity: DbModel    // invalidUpdateOfDbEntity should not expand
  protected def validUpdateOnDbEntity: DbModel      // validUpdateOnDbEntity should not expand
  protected def dbEntities: List[DbModel]           // dbEntities should not expand

  protected override def dependencies: DBIOAction[Unit, NoStream, Write]

  s"A WriteDao with $name " should {

    s"create a $name" in {
      async(dao.create(dbEntity))(_ shouldBe dbEntity)
    }

    s"not create a $name because model already exists" in {
      async(dao.create(invalidDuplicateOfDbEntity).failed)(
        _ shouldBe ModelAlreadyExists(invalidDuplicateOfDbEntity, Seq(dbEntity))
      )
    }

    s"not update a $name because model already exists" in {
      async(dao.update(invalidUpdateOfDbEntity).failed)(
        _ shouldBe ModelAlreadyExists(invalidUpdateOfDbEntity, dbEntity)
      )
    }

    s"update a $name properly" in {
      async(dao.update(validUpdateOnDbEntity))(_ shouldBe validUpdateOnDbEntity)
    }

    s"create many $name" in {
      async(dao.createMany(dbEntities))(
        _ should contain theSameElementsAs dbEntities
      )
      runAsync(dao.rows.filter(_.id.inSet(dbEntities.map(_.id))).map(_.id).result)(
        _ should contain theSameElementsAs dbEntities.map(_.id)
      )
    }

    s"delete a $name" in {
      async(dao.delete(dbEntity.id))(_.id shouldBe dbEntity.id)
      runAsync(dao.rows.filter(_.id === dbEntity.id).exists.result)(_ shouldBe false)
      async(dao.create(validUpdateOnDbEntity))(_ => ())
    }
  }
}

abstract class AbstractDaoSpec[T <: Table[
  DbModel
] & UniqueTable, DbModel <: UniqueDbModel[LwmModel], LwmModel <: UniqueEntity]
    extends WriteDaoSpec[T, DbModel] {

  protected override def dao: AbstractDao[T, DbModel, LwmModel]

  /** What reading with `atomic` returns. Only models which embed other entities differ from the plain one. */
  protected def lwmAtom: UniqueEntity = validUpdateOnDbEntity.toUniqueEntity

  s"A AbstractDao with $name " should {
    s"get a $name" in {
      async(dao.getSingle(dbEntity.id, atomic = false))(_.value shouldBe validUpdateOnDbEntity.toUniqueEntity)
      async(dao.getSingle(dbEntity.id))(_.value shouldBe lwmAtom)
    }
  }
}
