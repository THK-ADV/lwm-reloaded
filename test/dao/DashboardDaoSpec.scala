package dao

import java.sql.Timestamp
import java.time.LocalDate
import java.time.LocalDateTime
import java.util.UUID

import base.DateGenerator
import base.PostgresDbSpec
import database._
import database.helper.UserStatus
import database.helper.UserStatus._
import play.api.libs.json.JsNull
import play.api.libs.json.JsObject
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import security.LWMRole

final class DashboardDaoSpec extends PostgresDbSpec with DateGenerator {

  import profile.api._
  import utils.date.DateTimeOps.LocalDateConverter
  import utils.date.DateTimeOps.LocalTimeConverter

  private val dao   = app.injector.instanceOf(classOf[DashboardDao])
  private val today = LocalDate.now
  private val stamp = Timestamp.valueOf(LocalDateTime.of(2026, 10, 1, 12, 30, 59))

  private def semester(label: String, start: LocalDate) =
    SemesterDb(label, label, start.sqlDate, start.plusDays(60).sqlDate, start.plusDays(50).sqlDate)

  private def user(id: String, status: UserStatus, degree: Option[UUID] = None) =
    UserDb(id, s"Last-$id", s"First-$id", s"$id@example.org", status, degree.map(_ => id), degree)

  private val current = semester("current", today.minusDays(30))
  private val past    = semester("past", today.minusDays(200))
  private val degree  = DegreeDb("degree", "d")
  private val other   = DegreeDb("other", "o")
  private val room    = RoomDb("R1", "", 10)
  private val newRoom = RoomDb("R2", "", 10)

  private val student  = user("Student", StudentStatus, Some(degree.id))
  private val twin     = user("sTUDENT", StudentStatus, Some(other.id))
  private val friend   = user("friend", StudentStatus, Some(degree.id))
  private val employee = user("employee", EmployeeStatus)
  private val lecturer = user("lecturer", LecturerStatus)
  private val stranger = user("stranger", EmployeeStatus)

  private def course(name: String) = CourseDb(name, "", name, lecturer.id, 1)

  private val courseA = course("A")
  private val courseB = course("B")

  private val published = LabworkDb("published", "text", current.id, courseA.id, degree.id, published = true)
  private val open      = LabworkDb("open", "text", current.id, courseB.id, degree.id, subscribable = true)
  private val old       = LabworkDb("old", "text", past.id, courseA.id, degree.id, published = true)
  private val foreign   = LabworkDb("foreign", "text", current.id, courseB.id, other.id)
  private val removed   = LabworkDb("removed", "", current.id, courseB.id, degree.id, invalidated = Some(stamp))

  private val group    = GroupDb("G1", published.id, Set.empty)
  private val oldGroup = GroupDb("A0", published.id, Set.empty, invalidated = Some(stamp))
  private val groupB   = GroupDb("G2", foreign.id, Set.empty)

  private def entry(labwork: LabworkDb, group: GroupDb, day: Int) =
    ScheduleEntryDb(
      labwork.id,
      localTime(8).sqlTime,
      localTime(9, 30).sqlTime,
      today.plusDays(day).sqlDate,
      room.id,
      Set.empty,
      group.id
    )

  private val supervised = entry(published, group, 2)
  private val unattended = entry(published, group, 1)
  private val ofB        = entry(foreign, groupB, 0)
  private val ofPast     = entry(old, group, 0)
  private val invalid    = entry(published, group, 0).copy(invalidated = Some(stamp))

  private def card(labwork: LabworkDb, index: Int) =
    ReportCardEntryDb(
      student.id,
      labwork.id,
      s"card $index",
      today.plusDays(index).sqlDate,
      localTime(8).sqlTime,
      localTime(9).sqlTime,
      room.id,
      Set.empty,
      index
    )

  private val planned = card(published, 0)
  private val moved   = card(published, 1)
  private val hidden  = List(
    card(published, 2).copy(invalidated = Some(stamp)),
    card(open, 0),
    card(old, 0),
    card(published, 3).copy(student = friend.id)
  )

  private def move(day: Int, minute: Int, invalidated: Option[Timestamp] = None) =
    ReportCardRescheduledDb(
      moved.id,
      today.plusDays(day).sqlDate,
      localTime(14).sqlTime,
      localTime(15).sqlTime,
      newRoom.id,
      lastModified = Timestamp.valueOf(today.atTime(12, minute)),
      invalidated = invalidated
    )

  private val application = LabworkApplicationDb(open.id, student.id, Set(friend.id), stamp)

  private def evaluation(labwork: LabworkDb, label: String, bool: Boolean, int: Int) =
    ReportCardEvaluationDb(student.id, labwork.id, label, bool, int)

  private def dashboard(user: UserDb, ownEntriesOnly: Boolean = true)(assert: JsValue => Unit): Unit =
    async(dao.dashboard(user.id, ownEntriesOnly))(json => assert(Json.parse(json.value)))

  private def scheduled(json: JsValue) =
    (json \ "schedules").as[List[JsObject]].map { l =>
      (l \ "label").as[String] -> (l \ "entries").as[List[JsObject]].map(e => (e \ "id").as[UUID]).toSet
    }

  "A DashboardDao" should {

    "return what a student sees in the current semester" in {
      dashboard(student) { json =>
        (json \ "user" \ "id").as[UUID] shouldBe student.id
        (json \ "semester").get shouldBe Json.obj(
          "label" -> "current",
          "start" -> today.minusDays(30).toString,
          "end"   -> today.plusDays(30).toString
        )
        (json \ "labworks").get shouldBe Json.arr(
          Json.obj(
            "id"           -> open.id,
            "label"        -> "open",
            "description"  -> "text",
            "subscribable" -> true,
            "published"    -> false,
            "degree"       -> Json.obj("id" -> degree.id)
          ),
          Json.obj(
            "id"           -> published.id,
            "label"        -> "published",
            "description"  -> "text",
            "subscribable" -> false,
            "published"    -> true,
            "degree"       -> Json.obj("id" -> degree.id)
          )
        )
        (json \ "labworkApplications").get shouldBe Json.arr(
          Json.obj(
            "id"           -> application.id,
            "lastModified" -> "2026-10-01T12:30",
            "labwork"      -> Json.obj("id" -> open.id, "course" -> courseB.id),
            "friends"      -> Json.arr(Json.obj("id" -> friend.id))
          )
        )
        (json \ "schedules").get shouldBe Json.arr()
      }
    }

    "return published report cards at the latest valid slot, with the valid group" in
      dashboard(student) { json =>
        val List(labwork) = (json \ "reportCards").as[List[JsObject]]: @unchecked
        labwork - "entries" shouldBe Json.obj(
          "id"     -> published.id,
          "label"  -> "published",
          "course" -> Json.obj("id" -> courseA.id, "abbreviation" -> "A"),
          "group"  -> "G1"
        )

        def slot(index: Int, day: Int, start: String, end: String, room: String) =
          Json.obj(
            "label"           -> s"card $index",
            "assignmentIndex" -> index,
            "date"            -> today.plusDays(day).toString,
            "start"           -> start,
            "end"             -> end,
            "room"            -> room
          )

        (labwork \ "entries").as[Set[JsObject]] shouldBe Set(
          slot(0, 0, "08:00:00", "09:00:00", "R1"),
          slot(1, 7, "14:00:00", "15:00:00", "R2")
        )
      }

    "pass a labwork only if all valid evaluations are passed and sum up the bonus" in
      dashboard(student) { json =>
        (json \ "evaluationResults").get shouldBe Json.arr(
          Json.obj("course" -> "A", "semester" -> "past", "passed"    -> true, "bonus"  -> 5),
          Json.obj("course" -> "A", "semester" -> "current", "passed" -> false, "bonus" -> 1)
        )
      }

    "return an assistant's own entries" in
      dashboard(friend)(scheduled(_) shouldBe List("published" -> Set(supervised.id)))

    "return the entries of an employee's courses in the current semester" in {
      dashboard(employee) { json =>
        json.as[JsObject].keys shouldBe Set("semester", "schedules")
        scheduled(json) shouldBe List("published" -> Set(supervised.id))
      }
      dashboard(employee, ownEntriesOnly = false) { json =>
        scheduled(json) shouldBe List("published" -> Set(supervised.id, unattended.id))
        val List(labwork) = (json \ "schedules").as[List[JsObject]]: @unchecked
        (labwork \ "course").get shouldBe Json.obj("id" -> courseA.id, "abbreviation" -> "A")

        val entries = (labwork \ "entries").as[List[JsObject]].map(e => (e \ "id").as[UUID] -> e).toMap
        entries(supervised.id) shouldBe Json.obj(
          "id"          -> supervised.id,
          "date"        -> today.plusDays(2).toString,
          "start"       -> "08:00:00",
          "end"         -> "09:30:00",
          "room"        -> "R1",
          "group"       -> "G1",
          "supervisors" -> "F. Last-employee, F. Last-friend"
        )
        (entries(unattended.id) \ "supervisors").get shouldBe JsNull
      }
      dashboard(lecturer, ownEntriesOnly = false)(scheduled(_) shouldBe List("foreign" -> Set(ofB.id)))
      dashboard(stranger, ownEntriesOnly = false)(scheduled(_) shouldBe empty)
    }

    "use the account UUID even when imported CampusIDs differ in case only" in withLegacyCampusIds {
      runAsyncSequence(TableQuery[UserTable].forceInsert(twin))
      try
        dashboard(twin) { json =>
          (json \ "user" \ "id").as[UUID] shouldBe twin.id
          (json \ "labworks").as[List[JsObject]].map(l => (l \ "id").as[UUID]) shouldBe List(foreign.id)
          (json \ "reportCards").get shouldBe Json.arr()
          (json \ "evaluationResults").get shouldBe Json.arr()
        }
      finally runAsyncSequence(TableQuery[UserTable].filter(_.id === twin.id).delete)
    }

    "fail for unknown users" in
      async(dao.dashboard(UUID.randomUUID, ownEntriesOnly = true).failed)(_ shouldBe a[NoSuchElementException])
  }

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] = {
    val role                                                                          = RoleDb(LWMRole.CourseEmployee.label)
    val retired                                                                       = role.copy(id = UUID.randomUUID, invalidated = Some(stamp))
    def authority(u: UserDb, course: CourseDb, invalidated: Option[Timestamp] = None) =
      AuthorityDb(u.id, role.id, Some(course.id), invalidated = invalidated)

    DBIO.seq(
      TableQuery[DegreeTable].forceInsertAll(List(degree, other)),
      TableQuery[UserTable].forceInsertAll(List(student, friend, employee, lecturer, stranger)),
      TableQuery[SemesterTable].forceInsertAll(List(current, past)),
      TableQuery[RoomTable].forceInsertAll(List(room, newRoom)),
      TableQuery[RoleTable].forceInsertAll(List(role, retired)),
      TableQuery[CourseTable].forceInsertAll(List(courseA, courseB)),
      TableQuery[LabworkTable].forceInsertAll(List(published, open, old, foreign, removed)),
      TableQuery[AuthorityTable].forceInsertAll(
        List(
          AuthorityDb(stranger.id, retired.id, Some(courseA.id)),
          authority(friend, courseA),
          authority(employee, courseA),
          authority(employee, courseB, invalidated = Some(stamp)),
          authority(lecturer, courseB)
        )
      ),
      TableQuery[GroupTable].forceInsertAll(List(group, oldGroup, groupB)),
      TableQuery[GroupMembershipTable].forceInsertAll(
        List(group, oldGroup).map(g => GroupMembership(g.id, student.id))
      ),
      TableQuery[ScheduleEntryTable].forceInsertAll(List(supervised, unattended, ofB, ofPast, invalid)),
      TableQuery[ScheduleEntrySupervisorTable].forceInsertAll(
        List(friend, employee).map(u => ScheduleEntrySupervisor(supervised.id, u.id)) ++
          List(ofPast, invalid, ofB).map(e => ScheduleEntrySupervisor(e.id, employee.id))
      ),
      TableQuery[ReportCardEntryTable].forceInsertAll(planned :: moved :: hidden),
      TableQuery[ReportCardRescheduledTable]
        .forceInsertAll(List(move(7, 2), move(6, 1), move(5, 3, invalidated = Some(stamp)))),
      TableQuery[LabworkApplicationTable].forceInsertAll(
        List(
          application,
          LabworkApplicationDb(published.id, student.id, Set.empty, invalidated = Some(stamp)),
          LabworkApplicationDb(old.id, student.id, Set.empty)
        )
      ),
      TableQuery[LabworkApplicationFriendTable].forceInsert(LabworkApplicationFriend(application.id, friend.id)),
      TableQuery[ReportCardEvaluationTable].forceInsertAll(
        List(
          evaluation(published, "a", bool = true, 1),
          evaluation(published, "b", bool = false, 0),
          evaluation(old, "a", bool = true, 2),
          evaluation(old, "b", bool = true, 3),
          evaluation(old, "c", bool = false, 9).copy(invalidated = Some(stamp))
        )
      )
    )
  }
}
