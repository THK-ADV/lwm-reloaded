package controllers

import java.util.UUID

import scala.concurrent.Future

import auth.OAuthAuthorization
import auth.UserToken
import auth.VerifiedToken
import base.PostgresDbSpec
import database._
import database.helper.LdapUserStatus._
import play.api.inject.bind
import play.api.libs.json.JsArray
import play.api.libs.json.JsObject
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import play.api.mvc.Request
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

  private def employee(id: String) = UserDb(id, s"c-$id", s"l-$id", s"f-$id", s"$id@mail", EmployeeStatus, None, None)

  private def student(id: String, registration: String = "", degree: DegreeDb = degree) =
    UserDb(id, s"c-$id", s"l-$id", s"f-$id", s"$id@mail", StudentStatus, Some(registration), Some(degree.id))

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

  private val labwork     = LabworkDb("lab", "desc", semester.id, course.id, degree.id, subscribable = true)
  private val pastLabwork = LabworkDb("past", "desc", pastSemester.id, course.id, degree.id)
  private val removed     =
    LabworkDb("removed", "", semester.id, course.id, degree.id, invalidated = Some(course.lastModified))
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
      TableQuery[LabworkTable].forceInsertAll(List(labwork, pastLabwork, removed, otherLabwork)),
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
          LabworkApplicationDb(labwork.id, applicant.id, Set.empty, invalidated = Some(course.lastModified)),
          LabworkApplicationDb(otherLabwork.id, stranger.id, Set.empty)
        )
      )
    )

  private def send(user: UserDb, method: String, uri: String, body: Option[JsValue] = None) = {
    val request = FakeRequest(method, uri).withHeaders("X-User" -> user.systemId.toLowerCase)
    body.fold(route(app, request).get)(json => route(app, request.withJsonBody(json)).get)
  }

  private def read(user: UserDb, uri: String): JsValue = {
    val result = send(user, GET, uri)
    status(result) shouldBe OK
    contentType(result) shouldBe Some("application/json")
    contentAsJson(result)
  }

  private def systemIds(json: JsValue) = json.as[List[JsObject]].map(p => (p \ "systemId").as[String])

  private val courseUri = s"/courses/${course.id}"

  private def person(user: UserDb) =
    Json.obj("id" -> user.id, "systemId" -> user.systemId, "lastname" -> user.lastname, "firstname" -> user.firstname)

  "The api" should {

    "reject requests without a token, of unknown users and without permission" in {
      val buddies = s"/users/buddies/${degree.id}"

      status(route(app, FakeRequest(GET, buddies)).get) shouldBe UNAUTHORIZED
      status(send(stranger, GET, buddies)) shouldBe CONFLICT
      status(send(manager, GET, buddies)) shouldBe FORBIDDEN
      status(send(manager, GET, "/users")) shouldBe FORBIDDEN
      status(send(manager, GET, "/users/people")) shouldBe FORBIDDEN
      status(send(assistant, GET, s"$courseUri/users")) shouldBe FORBIDDEN
      status(send(lecturer, GET, s"$courseUri/authorities")) shouldBe FORBIDDEN
      status(send(lecturer, GET, s"$courseUri/labworks")) shouldBe FORBIDDEN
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
          "course" -> Json.obj("id" -> course.id, "abbreviation" -> course.abbreviation)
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
      status(send(assistant, GET, s"$courseUri/labworks/${removed.id}")) shouldBe NOT_FOUND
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

    "return people to choose from by status and degree" in {
      read(manager, s"$courseUri/users?status=student&degree=${otherDegree.id}") shouldBe Json.arr(person(stranger))
      systemIds(read(manager, s"$courseUri/users")) should contain theSameElementsAs people.map(_.systemId)
      systemIds(read(admin, "/users/people?status=employee&status=lecturer")) should contain theSameElementsAs
        List(admin, manager, lecturer).map(_.systemId)
      read(manager, s"$courseUri/users?status=lecturer&degree=${degree.id}") shouldBe JsArray.empty
      status(send(manager, GET, s"$courseUri/users?status=unknown")) shouldBe BAD_REQUEST
    }

    "return the students who applied in the courses of the current user" in {
      read(assistant, s"$courseUri/users/students") shouldBe Json.arr(person(applicant))
      read(admin, s"$courseUri/users/students") shouldBe JsArray.empty
    }

    "show students nothing but the system id of possible buddies" in {
      read(applicant, s"/users/buddies/${degree.id}").as[List[JsObject]] should contain theSameElementsAs
        List(assistant, applicant).map(s => Json.obj("id" -> s.id, "systemId" -> s.systemId))
    }

    "return all users with their degree" in {
      val users = read(admin, "/users").as[List[JsObject]]

      users should have size people.size.toLong
      users should contain(
        person(stranger) ++ Json.obj(
          "campusId"       -> stranger.campusId,
          "email"          -> stranger.email,
          "registrationId" -> "",
          "enrollment"     -> otherDegree.label
        )
      )
    }

    "resolve users by name and campus id" in {
      def post(uri: String, text: String) =
        contentAsJson(
          route(app, FakeRequest(POST, uri).withHeaders("X-User" -> admin.systemId).withTextBody(text)).get
        )

      val namesake = applicant.copy(systemId = "namesake", id = UUID.randomUUID)
      runAsyncSequence(TableQuery[UserTable].forceInsert(namesake))

      val byName = post("/users/resolveByName", "l-assistant, f-assistant\r\nl-applicant,f-applicant\nl-admin,f-admin")
      (byName \ "gmids").as[String] shouldBe "assistant"
      systemIds((byName \ "duplicates").get) should contain theSameElementsAs List("applicant", "namesake")
      (byName \ "unknown").as[List[String]] shouldBe List("l-admin,f-admin")

      val byId = post("/users/byCampusIds?map=systemId", "C-STRANGER\nc-admin\n\nnobody")
      byId shouldBe Json.obj("found" -> Json.arr("stranger", "admin"), "notFound" -> Json.arr("nobody"))

      runAsyncSequence(TableQuery[UserTable].filter(_.id === namesake.id).delete)
    }
  }
}

private class HeaderAuthorization extends OAuthAuthorization {
  def authorized[R](request: Request[R]): Future[VerifiedToken] =
    request.headers.get("X-User") match {
      case Some(id) => Future.successful(UserToken("", "", "", id, id, "", "", None, None))
      case None     => Future.failed(new Throwable("no token"))
    }
}
