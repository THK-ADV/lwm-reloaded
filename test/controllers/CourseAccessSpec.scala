package controllers

import java.util.UUID

import auth.OAuthAuthorization
import base.HeaderAuthorization
import base.PostgresDbSpec
import database._
import database.helper.UserStatus._
import play.api.inject.bind
import play.api.libs.json.JsArray
import play.api.libs.json.JsObject
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import play.api.test.FakeRequest
import play.api.test.Helpers._
import security.LWMRole
import security.LWMRole._
import slick.dbio.Effect.Write
import slick.jdbc.PostgresProfile.api._

/** Sends requests through routing, authorization and the database to check who gets to see or change what. */
class CourseAccessSpec extends PostgresDbSpec {

  import dao.AbstractDaoSpec._
  import utils.date.DateTimeOps.LocalDateConverter

  private val Seq(degree, otherDegree) = degrees.take(2): @unchecked

  private def employee(id: String) = UserDb(s"c-$id", s"l-$id", s"f-$id", s"$id@mail", EmployeeStatus, None, None)

  private def student(id: String, registration: String = "", degree: DegreeDb = degree) =
    UserDb(s"c-$id", s"l-$id", s"f-$id", s"$id@mail", StudentStatus, Some(registration), Some(degree.id))

  private val admin     = employee("admin")
  private val manager   = employee("Manager")
  private val lecturer  = employee("lecturer").copy(status = LecturerStatus)
  private val assistant = student("assistant")
  private val applicant = student("applicant")
  private val stranger  = student("stranger", degree = otherDegree)
  private val people    = List(admin, manager, lecturer, assistant, applicant, stranger)

  private val course      = CourseDb("course", "desc", "c1", lecturer.id, 1)
  private val otherCourse = CourseDb("other", "desc", "c2", lecturer.id, 2)

  private val semester = SemesterDb(
    "Wintersemester",
    "WS",
    java.time.LocalDate.of(2026, 9, 1).sqlDate,
    java.time.LocalDate.of(2027, 2, 28).sqlDate,
    java.time.LocalDate.of(2027, 2, 1).sqlDate
  )
  private val pastSemester = semester.copy(label = "past", id = UUID.randomUUID)

  private val labwork      = LabworkDb("lab", "desc", semester.id, course.id, degree.id, subscribable = true)
  private val pastLabwork  = LabworkDb("past", "desc", pastSemester.id, course.id, degree.id)
  private val otherLabwork = LabworkDb("other", "desc", semester.id, otherCourse.id, degree.id)

  private def role(role: LWMRole) = roles.find(_.label == role.label).get.id

  private val managerAuthority   = AuthorityDb(manager.id, role(CourseManager), Some(course.id))
  private val assistantAuthority = AuthorityDb(assistant.id, role(CourseAssistant), Some(course.id))
  private val otherAuthority     = AuthorityDb(lecturer.id, role(CourseManager), Some(otherCourse.id))

  protected override def bindings = Seq(bind(classOf[OAuthAuthorization]).to(classOf[HeaderAuthorization]))

  protected override def dependencies: DBIOAction[Unit, NoStream, Write] =
    DBIO.seq(
      TableQuery[DegreeTable].forceInsertAll(List(degree, otherDegree)),
      TableQuery[RoleTable].forceInsertAll(roles),
      TableQuery[UserTable].forceInsertAll(people),
      TableQuery[SemesterTable].forceInsertAll(List(semester, pastSemester)),
      TableQuery[CourseTable].forceInsertAll(List(course, otherCourse)),
      TableQuery[LabworkTable].forceInsertAll(List(labwork, pastLabwork, otherLabwork)),
      TableQuery[AuthorityTable].forceInsertAll(
        List(
          AuthorityDb(admin.id, role(Admin)),
          AuthorityDb(manager.id, role(EmployeeRole)),
          AuthorityDb(lecturer.id, role(EmployeeRole)),
          AuthorityDb(assistant.id, role(StudentRole)),
          AuthorityDb(applicant.id, role(StudentRole)),
          managerAuthority,
          assistantAuthority,
          otherAuthority
        )
      ),
      TableQuery[LabworkApplicationTable].forceInsertAll(
        List(
          LabworkApplicationDb(labwork.id, applicant.id, Set.empty),
          LabworkApplicationDb(otherLabwork.id, stranger.id, Set.empty)
        )
      )
    )

  private def send(user: UserDb, method: String, uri: String, body: Option[JsValue] = None) = {
    val request =
      FakeRequest(method, uri).withHeaders("X-User" -> user.campusId.toLowerCase, "X-Status" -> user.status.label)
    body.fold(route(app, request).get)(json => route(app, request.withJsonBody(json)).get)
  }

  private def read(user: UserDb, uri: String): JsValue = {
    val result = send(user, GET, uri)
    status(result) shouldBe OK
    contentType(result) shouldBe Some("application/json")
    contentAsJson(result)
  }

  private def campusIds(json: JsValue) = json.as[List[JsObject]].map(p => (p \ "campusId").as[String])

  private val courseUri = s"/courses/${course.id}"

  private def person(user: UserDb) =
    Json.obj("id" -> user.id, "campusId" -> user.campusId, "lastname" -> user.lastname, "firstname" -> user.firstname)

  "The api" should {
    "expose no deletion of users, rooms, semesters, labworks or report cards" in {
      List(
        s"/users/${manager.id}",
        s"/rooms/${UUID.randomUUID}",
        s"/semesters/${semester.id}",
        s"$courseUri/labworks/${labwork.id}",
        s"$courseUri/labworks/${labwork.id}/reportCardEntries"
      ).foreach { uri =>
        status(send(admin, DELETE, uri)) shouldBe NOT_FOUND
      }
    }

    "reject requests without a token, of unknown users and without permission" in {
      val buddies = s"/users/buddies/${degree.id}"

      status(route(app, FakeRequest(GET, buddies)).get) shouldBe UNAUTHORIZED
      status(send(stranger.copy(campusId = "unknown"), GET, buddies)) shouldBe CONFLICT
      status(send(stranger, GET, buddies)) shouldBe FORBIDDEN
      status(send(stranger, GET, "/authorities")) shouldBe FORBIDDEN
      status(send(manager, GET, buddies)) shouldBe FORBIDDEN
      status(send(manager, GET, "/users")) shouldBe FORBIDDEN
      status(send(manager, GET, "/users/people")) shouldBe FORBIDDEN
      status(send(assistant, GET, s"$courseUri/users")) shouldBe FORBIDDEN
      status(send(lecturer, GET, s"$courseUri/authorities")) shouldBe FORBIDDEN
      status(send(lecturer, GET, s"$courseUri/labworks")) shouldBe FORBIDDEN
    }

    "ignore legacy course-bound admin grants on every request and in the UI" in {
      val invalid = List(applicant, stranger).map(u => AuthorityDb(u.id, role(Admin), Some(course.id)))
      runAsyncSequence(TableQuery[AuthorityTable].forceInsertAll(invalid))
      try {
        status(send(stranger, GET, "/authorities")) shouldBe FORBIDDEN
        status(send(applicant, GET, "/users")) shouldBe FORBIDDEN
        status(send(manager, DELETE, s"$courseUri/authorities/${invalid.head.id}")) shouldBe BAD_REQUEST
        status(send(applicant, GET, s"$courseUri/labworks")) shouldBe FORBIDDEN
        (read(applicant, "/authorities") \\ "label").map(_.as[String]) shouldBe Seq(StudentRole.label)
        (read(manager, s"$courseUri/authorities") \\ "label").map(_.as[String]) should not contain (Admin.label)
      } finally runAsyncSequence(TableQuery[AuthorityTable].filter(_.id.inSet(invalid.map(_.id))).delete)
    }

    "limit student partner selection to their degree" in {
      read(applicant, s"/users/buddies/${otherDegree.id}") shouldBe JsArray.empty
      val hint = read(applicant, s"/labworks/${labwork.id}/users/${applicant.id}/buddies/${stranger.campusId}")
      hint.as[JsObject].keys shouldBe Set("message")
      (hint \ "message").as[String] should include("existiert nicht")
      read(admin, s"/users/buddies/${otherDegree.id}").as[List[JsObject]] should have size 1
    }

    "reject direct registration of an inactive account" in {
      val blocked = applicant.copy(
        id = UUID.randomUUID,
        campusId = "blocked-cid",
        disabledAt = Some(course.lastModified)
      )
      runAsyncSequence(TableQuery[UserTable].forceInsert(blocked))
      try {
        status(send(blocked, POST, "/users")) shouldBe FORBIDDEN
        status(send(blocked, GET, "/authorities")) shouldBe FORBIDDEN
      } finally runAsyncSequence(TableQuery[UserTable].filter(_.id === blocked.id).delete)
    }

    "apply changed authorities to the next request" in {
      status(send(applicant, GET, s"$courseUri/labworks")) shouldBe FORBIDDEN

      val temporary = AuthorityDb(applicant.id, role(CourseAssistant), Some(course.id))
      runAsyncSequence(TableQuery[AuthorityTable].forceInsert(temporary))
      status(send(applicant, GET, s"$courseUri/labworks")) shouldBe OK

      runAsyncSequence(TableQuery[AuthorityTable].filter(_.id === temporary.id).delete)
      status(send(applicant, GET, s"$courseUri/labworks")) shouldBe FORBIDDEN
    }

    "return the authorities of the current user" in {
      val json = read(manager, "/authorities").as[List[JsObject]]

      json should have size 2
      json should contain(
        Json.obj(
          "id"     -> managerAuthority.id,
          "user"   -> person(manager),
          "role"   -> Json.obj("label" -> CourseManager.label),
          "course" -> Json.obj(
            "id"               -> course.id,
            "abbreviation"     -> course.abbreviation,
            "lecturerLastname" -> lecturer.lastname
          )
        )
      )
      json.filterNot(_.keys.contains("course")).map(a => (a \ "role" \ "label").as[String]) shouldBe
        List(EmployeeRole.label)
    }

    "return the authorities of a course" in {
      read(assistant, s"$courseUri/authorities").as[List[JsObject]].map(a => (a \ "id").as[UUID]) should
        contain theSameElementsAs List(managerAuthority.id, assistantAuthority.id)
    }

    "assign and remove roles within the course only" in {
      def assign(role: UUID, course: UUID) =
        send(
          manager,
          POST,
          s"$courseUri/authorities",
          Some(Json.obj("user" -> applicant.id, "role" -> role, "course" -> course))
        )

      status(assign(role(Admin), course.id)) shouldBe BAD_REQUEST
      status(assign(role(EmployeeRole), course.id)) shouldBe BAD_REQUEST

      val created = assign(role(CourseAssistant), otherCourse.id)
      status(created) shouldBe CREATED
      (contentAsJson(created) \ "course" \ "id").as[UUID] shouldBe course.id

      val authority = (contentAsJson(created) \ "id").as[UUID]
      status(send(manager, DELETE, s"$courseUri/authorities/$authority")) shouldBe OK
      status(send(manager, DELETE, s"$courseUri/authorities/${otherAuthority.id}")) shouldBe BAD_REQUEST
    }

    "return the valid labworks of a course, with the number of applications for those who may know it" in {
      def applications(user: UserDb, query: String = "") =
        read(user, s"$courseUri/labworks$query")
          .as[List[JsObject]]
          .map(l => (l \ "id").as[UUID] -> (l \ "applications").asOpt[Int])
          .toMap

      applications(manager) shouldBe Map(labwork.id -> Some(1), pastLabwork.id -> Some(0))
      applications(admin, s"?semester=${semester.id}") shouldBe Map(labwork.id -> Some(1))
      applications(assistant) shouldBe Map(labwork.id -> None, pastLabwork.id -> None)
      read(lecturer, s"/courses/${otherCourse.id}/labworks?semester=${pastSemester.id}") shouldBe JsArray.empty
    }

    "return a labwork of the course" in {
      read(assistant, s"$courseUri/labworks/${labwork.id}") shouldBe Json.obj(
        "id"           -> labwork.id,
        "label"        -> "lab",
        "description"  -> "desc",
        "subscribable" -> true,
        "published"    -> false,
        "semester"     -> Json.obj(
          "id"           -> semester.id,
          "label"        -> semester.label,
          "abbreviation" -> semester.abbreviation,
          "start"        -> "2026-09-01",
          "end"          -> "2027-02-28",
          "examStart"    -> "2027-02-01"
        ),
        "course" -> Json.obj("id" -> course.id, "abbreviation" -> course.abbreviation),
        "degree" -> Json.obj("id" -> degree.id, "label" -> degree.label, "abbreviation" -> degree.abbreviation)
      )
      status(send(assistant, GET, s"$courseUri/labworks/${otherLabwork.id}")) shouldBe NOT_FOUND
      status(send(assistant, GET, s"$courseUri/labworks/${UUID.randomUUID}")) shouldBe NOT_FOUND
    }

    "create and update labworks within the course only" in {
      def protocol(l: LabworkDb) =
        Some(
          Json.obj(
            "label"        -> l.label,
            "description"  -> "changed",
            "semester"     -> l.semester,
            "course"       -> l.course,
            "degree"       -> l.degree,
            "subscribable" -> l.subscribable,
            "published"    -> true
          )
        )

      val updated = send(manager, PUT, s"$courseUri/labworks/${pastLabwork.id}", protocol(pastLabwork))
      status(updated) shouldBe OK
      (contentAsJson(updated) \ "description").as[String] shouldBe "changed"
      status(send(manager, PUT, s"$courseUri/labworks/${otherLabwork.id}", protocol(otherLabwork))) shouldBe BAD_REQUEST

      val created = send(manager, POST, s"$courseUri/labworks", protocol(otherLabwork))
      status(created) shouldBe CREATED
      (contentAsJson(created) \ "course" \ "id").as[UUID] shouldBe course.id
      runAsyncSequence(
        TableQuery[LabworkTable].filter(_.id === (contentAsJson(created) \ "id").as[UUID]).delete
      )
    }

    "let managers add and change local blacklists of their timetables only" in {
      val timetable = TimetableDb(labwork.id, Set.empty, semester.start, Set.empty)
      val other     = TimetableDb(otherLabwork.id, Set.empty, semester.start, Set.empty)
      runAsyncSequence(TableQuery[TimetableTable].forceInsertAll(List(timetable, other)))

      def body(label: String) =
        Some(
          Json.obj(
            "label"  -> label,
            "date"   -> "2026-12-01",
            "start"  -> "08:00:00",
            "end"    -> "10:00:00",
            "global" -> false
          )
        )
      val path = s"$courseUri/timetables/${timetable.id}/blacklists"

      status(send(manager, POST, "/blacklists", body("old route"))) shouldBe FORBIDDEN
      status(send(assistant, POST, path, body("exam"))) shouldBe FORBIDDEN
      status(send(lecturer, POST, path, body("exam"))) shouldBe FORBIDDEN
      status(
        send(manager, POST, s"/courses/${otherCourse.id}/timetables/${other.id}/blacklists", body("exam"))
      ) shouldBe FORBIDDEN
      status(send(manager, POST, s"$courseUri/timetables/${other.id}/blacklists", body("exam"))) shouldBe BAD_REQUEST

      val created = send(manager, POST, path, body("exam"))
      status(created) shouldBe CREATED
      val exam = (contentAsJson(created) \ "localBlacklist").as[List[JsObject]].head
      (exam \ "global").as[Boolean] shouldBe false
      val id = (exam \ "id").as[UUID]

      status(send(lecturer, PUT, s"$path/$id", body("x"))) shouldBe FORBIDDEN
      val updated = send(manager, PUT, s"$path/$id", body("moved"))
      status(updated) shouldBe OK
      (contentAsJson(updated) \ "localBlacklist" \\ "label").map(_.as[String]) shouldBe Seq("moved")
      status(send(admin, PUT, s"$path/$id", body("admin"))) shouldBe OK
      status(send(manager, DELETE, s"$path/$id")) shouldBe OK

      runAsyncSequence(
        TableQuery[TimetableBlacklistTable].delete,
        TableQuery[BlacklistTable].delete,
        TableQuery[TimetableTable].delete
      )
    }

    "return people to choose from by status and degree" in {
      read(manager, s"$courseUri/users?status=student&degree=${otherDegree.id}") shouldBe Json.arr(person(stranger))
      campusIds(read(manager, s"$courseUri/users")) should contain theSameElementsAs people.map(_.campusId)
      campusIds(read(admin, "/users/people?status=employee&status=lecturer")) should contain theSameElementsAs
        List(admin, manager, lecturer).map(_.campusId)
      read(manager, s"$courseUri/users?status=lecturer&degree=${degree.id}") shouldBe JsArray.empty
      status(send(manager, GET, s"$courseUri/users?status=unknown")) shouldBe BAD_REQUEST
    }

    "return the students who applied in the courses of the current user" in {
      val today           = java.time.LocalDate.now
      val term            = TableQuery[SemesterTable].filter(_.id === semester.id)
      val assistantStatus = TableQuery[UserTable].filter(_.id === assistant.id).map(_.status)
      val managerStatus   = TableQuery[UserTable].filter(_.id === manager.id).map(_.status)
      runAsyncSequence(
        term.map(s => (s.start, s.end)).update((today.minusDays(1).sqlDate, today.plusDays(1).sqlDate)),
      )
      try {
        read(assistant, s"$courseUri/users/students") shouldBe Json.arr(person(applicant))
        runAsyncSequence(term.map(_.end).update(today.minusDays(1).sqlDate))
        read(assistant, s"$courseUri/users/students") shouldBe JsArray.empty
        read(manager, s"$courseUri/users/students") shouldBe Json.arr(person(applicant))

        // A change in the directory status need not have changed the basic role.
        runAsyncSequence(assistantStatus.update(LecturerStatus), managerStatus.update(StudentStatus))
        status(send(manager, GET, s"$courseUri/users/students")) shouldBe CONFLICT
        status(send(assistant, GET, s"$courseUri/users/students")) shouldBe CONFLICT
        read(assistant.copy(status = LecturerStatus), s"$courseUri/users/students") shouldBe Json.arr(person(applicant))
        read(manager.copy(status = StudentStatus), s"$courseUri/users/students") shouldBe JsArray.empty
      } finally
        runAsyncSequence(
          assistantStatus.update(assistant.status),
          managerStatus.update(manager.status),
          term.update(semester),
        )
      read(admin, s"$courseUri/users/students") shouldBe JsArray.empty
    }

    "show students nothing but the CampusID of possible buddies" in {
      read(applicant, s"/users/buddies/${degree.id}").as[List[JsObject]] should contain theSameElementsAs
        List(assistant, applicant).map(s => Json.obj("id" -> s.id, "campusId" -> s.campusId))
    }

    "return all users with their degree" in {
      val users = read(admin, "/users").as[List[JsObject]]

      users should have size people.size.toLong
      users should contain(
        person(stranger) ++ Json.obj(
          "email"          -> stranger.email,
          "registrationId" -> "",
          "enrollment"     -> otherDegree.label
        )
      )
    }

    "hand the course manager grant over to a new lecturer" in {
      val otherUri                               = s"/courses/${otherCourse.id}"
      def update(user: UserDb, lecturer: UserDb) =
        send(
          user,
          PUT,
          s"$otherUri?atomic=true",
          Some(
            Json.obj(
              "label"         -> otherCourse.label,
              "description"   -> "changed",
              "abbreviation"  -> otherCourse.abbreviation,
              "lecturer"      -> lecturer.id,
              "semesterIndex" -> otherCourse.semesterIndex
            )
          )
        )

      status(update(manager, manager)) shouldBe FORBIDDEN
      status(send(manager, GET, s"$otherUri/authorities")) shouldBe FORBIDDEN

      val changed = update(lecturer, manager)
      status(changed) shouldBe OK
      (contentAsJson(changed) \ "lecturer" \ "id").as[UUID] shouldBe manager.id
      (contentAsJson(changed) \ "description").as[String] shouldBe "changed"
      status(send(lecturer, GET, s"$otherUri/authorities")) shouldBe FORBIDDEN
      (read(manager, s"$otherUri/authorities") \\ "user").map(u => (u \ "id").as[UUID]) shouldBe Seq(manager.id)

      // An admin restores the original lecturer, so that the other examples keep their data.
      status(update(admin, lecturer)) shouldBe OK
      status(send(manager, GET, s"$otherUri/authorities")) shouldBe FORBIDDEN
      status(send(lecturer, GET, s"$otherUri/authorities")) shouldBe OK
    }

    "create no course without a manager" in {
      val label = TableQuery[RoleTable].filter(_.id === role(CourseManager)).map(_.label)
      val body  = Json.obj(
        "label"         -> "new",
        "description"   -> "",
        "abbreviation"  -> "new",
        "lecturer"      -> lecturer.id,
        "semesterIndex" -> 3
      )
      runAsyncSequence(label.update("unavailable"))
      try status(send(admin, POST, "/courses", Some(body))) shouldBe BAD_REQUEST
      finally runAsyncSequence(label.update(CourseManager.label))
      runAsync(TableQuery[CourseTable].filter(_.label === "new").exists.result)(_ shouldBe false)
    }

    "resolve users by name and campus id" in {
      def post(uri: String, text: String) =
        contentAsJson(
          route(app, FakeRequest(POST, uri).withHeaders("X-User" -> admin.campusId).withTextBody(text)).get
        )

      val namesake = applicant.copy(campusId = "namesake", id = UUID.randomUUID)
      runAsyncSequence(TableQuery[UserTable].forceInsert(namesake))

      val byName = post("/users/resolveByName", "l-assistant, f-assistant\r\nl-applicant,f-applicant\nl-admin,f-admin")
      (byName \ "campusIds").as[String] shouldBe assistant.campusId
      campusIds((byName \ "duplicates").get) should contain theSameElementsAs List(
        applicant.campusId,
        namesake.campusId
      )
      (byName \ "unknown").as[List[String]] shouldBe List("l-admin,f-admin")

      val byId = post("/users/byCampusIds?map=campusId", "C-STRANGER\nc-admin\n\nnobody")
      byId shouldBe Json.obj("found" -> Json.arr(stranger.campusId, admin.campusId), "notFound" -> Json.arr("nobody"))

      runAsyncSequence(TableQuery[UserTable].filter(_.id === namesake.id).delete)
    }
  }
}
