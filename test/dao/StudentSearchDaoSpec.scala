package dao

import java.sql.Timestamp
import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.global

import base.PostgresDbSpec
import database._
import database.helper.UserStatus
import database.helper.UserStatus._
import play.api.libs.json.JsObject
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import security.LWMRole

final class StudentSearchDaoSpec extends PostgresDbSpec {

  import profile.api._
  import utils.date.DateTimeOps.LocalDateConverter
  import utils.date.DateTimeOps.LocalTimeConverter

  private val dao         = app.injector.instanceOf(classOf[StudentSearchDao])
  private val authorities = app.injector.instanceOf(classOf[AuthorityDao])
  private val today       = LocalDate.now

  private def semester(label: String, start: LocalDate) =
    SemesterDb(label, label, start.sqlDate, start.plusDays(60).sqlDate, start.plusDays(50).sqlDate)

  private def user(id: String, status: UserStatus, degree: Option[UUID] = None) =
    UserDb(id, s"Last-$id", s"First-$id", s"$id@example.org", status, degree.map(_ => id), degree)

  private val current = semester("current", today.minusDays(30))
  private val past    = semester("past", today.minusDays(200))
  private val degree  = DegreeDb("degree", "d")
  private val room    = RoomDb("R1", "", 10)
  private val newRoom = RoomDb("R2", "", 10)

  private val student   = user("student", StudentStatus, Some(degree.id))
  private val newcomer  = user("newcomer", StudentStatus, Some(degree.id))
  private val assistant = user("assistant", StudentStatus, Some(degree.id))
  private val former    = user("former", EmployeeStatus).copy(disabledAt = Some(Timestamp.valueOf(today.atStartOfDay)))
  private val adminRole = RoleDb(LWMRole.Admin.label)
  private val admin     = user("admin", EmployeeStatus)
  private val stranger  = user("stranger", EmployeeStatus)
  private val employee  = user("employee", EmployeeStatus)
  private val lecturer  = user("lecturer", LecturerStatus)

  private def course(name: String) = CourseDb(name, "", name, lecturer.id, 1)

  private val courseA = course("A")
  private val courseB = course("B")
  private val courseC = course("C")

  private def labwork(label: String, course: CourseDb, semester: SemesterDb) =
    LabworkDb(label, "", semester.id, course.id, degree.id)

  private val pastA    = labwork("pastA", courseA, past)
  private val currentB = labwork("currentB", courseB, current)
  private val pastB    = labwork("pastB", courseB, past)
  private val currentC = labwork("currentC", courseC, current)
  private val labworks = List(pastA, currentB, pastB, currentC)

  private def card(labwork: LabworkDb, index: Int) =
    ReportCardEntryDb(
      student.id,
      labwork.id,
      s"card $index",
      today.sqlDate,
      LocalTime.of(8, 0).sqlTime,
      LocalTime.of(9, 0).sqlTime,
      room.id,
      index
    )

  private val first     = card(currentB, 0)
  private val entryType = ReportCardEntryTypeDb(first.id, "Testat", Some(true), 3)

  private def move(minute: Int) =
    ReportCardRescheduledDb(
      first.id,
      today.plusDays(minute).sqlDate,
      LocalTime.of(14, 0).sqlTime,
      LocalTime.of(15, 0).sqlTime,
      newRoom.id,
      reason = Some("Privat"),
      lastModified = Timestamp.valueOf(today.atTime(12, minute)),
    )

  private val moves = List(move(2), move(1))

  private def search(viewer: UserDb, target: UserDb = student)(assert: JsValue => Unit): Unit =
    async(reportCards(viewer, target.id))(json => assert(Json.parse(json.value)))

  private def reportCards(viewer: UserDb, target: UUID) =
    authorities.currentUser(viewer.campusId).flatMap(user => dao.reportCards(user.get, target))

  private def visible(json: JsValue) =
    (json \ "courses").as[List[JsObject]].map { c =>
      (c \ "abbreviation")
        .as[String] -> (c \ "labworks" \\ "label").map(_.as[String]).filter(labworks.map(_.label).contains)
    }

  "A StudentSearchDao" should {

    "show all report cards to admins, courses of the current semester and recent labworks first" in
      search(admin)(
        visible(_) shouldBe List("B" -> Seq("currentB", "pastB"), "C" -> Seq("currentC"), "A" -> Seq("pastA"))
      )

    "show employees and lecturers all semesters of their own courses only" in {
      search(employee)(visible(_) shouldBe List("B" -> Seq("currentB", "pastB")))
      search(lecturer)(visible(_) shouldBe List("B" -> Seq("currentB", "pastB"), "A" -> Seq("pastA")))
    }

    "show student assistants the current semester of their own courses only" in
      search(assistant)(visible(_) shouldBe List("B" -> Seq("currentB")))

    "refuse users without a valid admin role or course authority" in
      List(student, stranger).foreach { viewer =>
        async(reportCards(viewer, student.id).failed)(_ shouldBe a[NoSuchElementException])
      }

    "hide profiles outside the viewer's courses, including with a legacy course-bound admin grant" in {
      val legacy = AuthorityDb(assistant.id, adminRole.id, Some(courseC.id))
      runAsyncSequence(TableQuery[AuthorityTable].forceInsert(legacy))
      search(assistant)(visible(_) shouldBe List("B" -> Seq("currentB")))
      async(reportCards(assistant, newcomer.id).failed)(_ shouldBe a[NoSuchElementException])
      runAsyncSequence(
        TableQuery[AuthorityTable].filter(_.id === legacy.id).delete,
        TableQuery[LabworkApplicationTable].forceInsert(LabworkApplicationDb(currentB.id, newcomer.id, Set.empty))
      )
      search(assistant, newcomer)(visible(_) shouldBe empty)
    }

    "fail for unknown or inactive students" in {
      async(reportCards(admin, former.id).failed)(_ shouldBe a[NoSuchElementException])
      async(reportCards(admin, UUID.randomUUID).failed)(_ shouldBe a[NoSuchElementException])
    }

    "return a student without report cards" in
      search(admin, newcomer) { json =>
        json shouldBe Json.obj(
          "user" -> Json.obj(
            "id"         -> newcomer.id,
            "campusId"   -> "newcomer",
            "lastname"   -> "Last-newcomer",
            "firstname"  -> "First-newcomer",
            "email"      -> "newcomer@example.org",
            "enrollment" -> "degree"
          ),
          "semester" -> current.id,
          "courses"  -> Json.arr()
        )
      }

    "return valid entries by index with their types, moves and number of annotations" in
      search(assistant) { json =>
        val entries = (json \ "courses" \ 0 \ "labworks" \ 0 \ "reportCardEntries").as[List[JsObject]]
        entries.map(e => (e \ "assignmentIndex").as[Int]) shouldBe List(0, 1)
        entries.map(e => (e \ "annotations").as[Int]) shouldBe List(2, 0)
        entries.head - "reschedules" - "annotations" shouldBe Json.obj(
          "id"              -> first.id,
          "label"           -> "card 0",
          "assignmentIndex" -> 0,
          "date"            -> today.toString,
          "start"           -> "08:00:00",
          "end"             -> "09:00:00",
          "room"            -> Json.obj("id" -> room.id, "label" -> "R1"),
          "entryTypes"      -> Json.arr(
            Json.obj("id" -> entryType.id, "entryType" -> "Testat", "bool" -> true, "int" -> 3)
          )
        )
        (entries.head \ "reschedules").get shouldBe Json.toJson(List(moves(1) -> 1, moves.head -> 2).map {
          case (m, minute) =>
            Json.obj(
              "id"           -> m.id,
              "date"         -> today.plusDays(minute).toString,
              "start"        -> "14:00:00",
              "end"          -> "15:00:00",
              "room"         -> Json.obj("id" -> newRoom.id, "label" -> "R2"),
              "reason"       -> "Privat",
              "lastModified" -> s"${today}T12:0$minute"
            )
        })
      }
  }

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] = {

    val role                                                      = RoleDb(LWMRole.CourseEmployee.label)
    def authority(u: UserDb, r: RoleDb, course: Option[CourseDb]) =
      AuthorityDb(u.id, r.id, course.map(_.id))

    DBIO.seq(
      TableQuery[DegreeTable].forceInsert(degree),
      TableQuery[UserTable]
        .forceInsertAll(List(student, newcomer, assistant, former, admin, stranger, employee, lecturer)),
      TableQuery[SemesterTable].forceInsertAll(List(current, past)),
      TableQuery[RoomTable].forceInsertAll(List(room, newRoom)),
      TableQuery[RoleTable].forceInsertAll(List(adminRole, role)),
      TableQuery[CourseTable].forceInsertAll(List(courseA, courseB, courseC)),
      TableQuery[LabworkTable].forceInsertAll(labworks),
      TableQuery[AuthorityTable].forceInsertAll(
        List(
          authority(admin, adminRole, None),
          authority(student, role, None),
          authority(employee, role, Some(courseB)),
          authority(lecturer, role, Some(courseA)),
          authority(lecturer, role, Some(courseB)),
          authority(assistant, role, Some(courseA)),
          authority(assistant, role, Some(courseB))
        )
      ),
      TableQuery[ReportCardEntryTable].forceInsertAll(
        List(
          card(currentB, 1),
          first,
          card(currentB, 3).copy(student = assistant.id)
        ) ++ List(pastA, pastB, currentC).map(card(_, 0))
      ),
      TableQuery[ReportCardEntryTypeTable].forceInsert(entryType),
      TableQuery[ReportCardRescheduledTable].forceInsertAll(moves),
      TableQuery[AnnotationTable].forceInsertAll(
        List(
          AnnotationDb(first.id, employee.id, "a"),
          AnnotationDb(first.id, lecturer.id, "b"),
        )
      )
    )
  }
}
