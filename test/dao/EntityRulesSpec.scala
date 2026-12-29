package dao

import java.sql.Timestamp
import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import scala.reflect.ClassTag
import scala.util.Failure
import scala.util.Success
import scala.util.Try

import base.PostgresDbSpec
import dao.helper.ModelAlreadyExists
import database._
import database.helper.UserStatus.LecturerStatus
import models.UniqueDbEntity
import utils.date.DateTimeOps._

/** What identifies the entities that the inherited operations create and change, and that every column is mapped. */
final class EntityRulesSpec extends PostgresDbSpec {

  import slick.jdbc.PostgresProfile.api._

  private val day = LocalDate.of(2026, 3, 29)

  // Two of each, already stored, for the entities that refer to them.
  private val lecturers = List("a", "b").map(UserDb(_, "", "", "", LecturerStatus, None, None))
  private val roles     = List("a", "b").map(RoleDb(_))
  private val degrees   = List("a", "b").map(l => DegreeDb(l, l))
  private val semesters = List("a", "b").map(l => SemesterDb(l, l, day.sqlDate, day.sqlDate, day.sqlDate))
  private val courses   = List("a", "b").map(l => CourseDb(l, l, l, lecturers.head.id, 1))
  private val labworks  =
    List("a", "b").map(LabworkDb(_, "", semesters.head.id, courses.head.id, degrees.head.id))

  private def dao[D](using ClassTag[D]): D = app.injector.instanceOf[D]

  private def columns(row: Any) = row.asInstanceOf[Product].productIterator.filterNot(_.isInstanceOf[Timestamp]).toList

  /**
   * `twin` has the same key as the stored row and `changed` is a valid update, both with other values everywhere else.
   * Each of `others` differs from the stored row in one part of the key.
   */
  private def key[T <: Table[Row] & UniqueTable, Row <: UniqueDbEntity](name: String, dao: WriteDao[T, Row])(
      row: Row,
      twin: Row,
      changed: Row
  )(others: (UUID => Row)*): Unit =
    name in {
      def stored(expected: Row) =
        runAsync(dao.tableQuery.filter(_.id === row.id).result.head)(r => columns(r) shouldBe columns(expected))

      async(dao.create(row))(_ => stored(row))
      async(dao.create(twin).failed)(_ shouldBe ModelAlreadyExists(twin, Seq(row)))
      others.foreach { other =>
        async(dao.update(other(row.id)).failed)(_ shouldBe ModelAlreadyExists(other(row.id), row))
        async(dao.create(other(UUID.randomUUID)))(_ => ())
      }
      stored(row)
      async(dao.update(changed))(_ => stored(changed))
    }

  "The key of an entity" should {
    val degree = DegreeDb("Informatik", "AI")
    key[DegreeTable, DegreeDb]("identify a degree by its abbreviation", dao[DegreeDao])(
      degree,
      DegreeDb("twin", "ai"),
      degree.copy(label = "changed")
    )(id => degree.copy(abbreviation = "WI", id = id))

    val room = RoomDb("R1", "Pool", 20)
    key[RoomTable, RoomDb]("identify a room by its label", dao[RoomDao])(
      room,
      RoomDb("r1", "twin", 1),
      room.copy(description = "changed", capacity = 1)
    )(id => room.copy(label = "R2", id = id))

    val semester = SemesterDb("WS", "ws", day.sqlDate, day.plusDays(9).sqlDate, day.plusDays(1).sqlDate)
    key[SemesterTable, SemesterDb]("identify a semester by label, start and end", dao[SemesterDao])(
      semester,
      semester.copy(abbreviation = "twin", examStart = day.sqlDate, id = UUID.randomUUID),
      semester.copy(abbreviation = "changed", examStart = day.plusDays(2).sqlDate)
    )(
      id => semester.copy(label = "SS", id = id),
      id => semester.copy(start = day.plusDays(1).sqlDate, id = id),
      id => semester.copy(end = day.plusDays(8).sqlDate, id = id)
    )

    val course = CourseDb("Mathe", "text", "MA1", lecturers.head.id, 1)
    key[CourseTable, CourseDb]("keep the lecturer of a course", dao[CourseDao])(
      course,
      course.copy(label = "twin", semesterIndex = 2),
      course.copy(label = "changed", description = "changed", abbreviation = "changed", semesterIndex = 3)
    )(id => course.copy(lecturer = lecturers(1).id, id = id))

    val labwork = LabworkDb("Lab", "text", semesters.head.id, courses.head.id, degrees.head.id)
    key[LabworkTable, LabworkDb]("identify a labwork by label, semester, course and degree", dao[LabworkDao])(
      labwork,
      labwork.copy(label = "lab", description = "twin", published = true, id = UUID.randomUUID),
      labwork.copy(description = "changed", subscribable = true, published = true)
    )(
      id => labwork.copy(label = "Lab 2", id = id),
      id => labwork.copy(semester = semesters(1).id, id = id),
      id => labwork.copy(course = courses(1).id, id = id),
      id => labwork.copy(degree = degrees(1).id, id = id)
    )

    val timetable = TimetableDb(labworks.head.id, Set.empty, day.sqlDate, Set.empty)
    key[TimetableTable, TimetableDb]("identify a timetable by its labwork", dao[TimetableDao])(
      timetable,
      timetable.copy(start = day.plusDays(1).sqlDate, id = UUID.randomUUID),
      timetable.copy(start = day.plusDays(2).sqlDate)
    )(id => timetable.copy(labwork = labworks(1).id, id = id))

    val authority = AuthorityDb(lecturers.head.id, roles.head.id, Some(courses.head.id))
    key[AuthorityTable, AuthorityDb]("identify an authority by user, role and course", dao[AuthorityDao])(
      authority,
      authority.copy(id = UUID.randomUUID),
      authority
    )(
      id => authority.copy(user = lecturers(1).id, id = id),
      id => authority.copy(role = roles(1).id, id = id),
      id => authority.copy(course = Some(courses(1).id), id = id)
    )

    val holiday = BlacklistDb.entireDay("Ostern", day, global = true)
    key[BlacklistTable, BlacklistDb]("identify a global blacklist by its day", dao[BlacklistDao])(
      holiday,
      holiday.copy(label = "twin", start = LocalTime.of(8, 0).sqlTime, id = UUID.randomUUID),
      holiday.copy(label = "changed", start = LocalTime.of(8, 0).sqlTime, end = LocalTime.of(9, 0).sqlTime)
    )(id => holiday.copy(date = day.plusDays(1).sqlDate, id = id))
  }

  "A local blacklist" should {
    "be refused on a global one and next to one with the same label only" in {
      val local  = BlacklistDb.entireDay("a", day, global = false)
      val global = local.copy(label = "g", global = true, id = UUID.randomUUID)

      def add(existing: BlacklistDb, added: BlacklistDb)(result: Try[BlacklistDb]): Unit = {
        runAsyncSequence(TableQuery[BlacklistTable].delete)
        async(dao[BlacklistDao].createManyPartial(List(existing, added)))(_ shouldBe List(Success(existing), result))
      }
      def refused(existing: BlacklistDb, added: BlacklistDb): Unit =
        add(existing, added)(Failure(ModelAlreadyExists(added, Seq(existing))))
      def accepted(existing: BlacklistDb, added: BlacklistDb): Unit = add(existing, added)(Success(added))

      refused(global, local)
      refused(local, local.copy(id = UUID.randomUUID))
      accepted(local, local.copy(label = "b", id = UUID.randomUUID))
      accepted(local, global)
    }
  }

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(
      TableQuery[UserTable] ++= lecturers,
      TableQuery[RoleTable] ++= roles,
      TableQuery[DegreeTable] ++= degrees,
      TableQuery[SemesterTable] ++= semesters,
      TableQuery[CourseTable] ++= courses,
      TableQuery[LabworkTable] ++= labworks
    )
}
