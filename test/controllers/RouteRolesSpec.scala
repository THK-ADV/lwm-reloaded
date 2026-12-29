package controllers

import java.util.UUID

import base.AccessSpec
import dao.AbstractDaoSpec
import database._
import database.helper.UserStatus
import database.helper.UserStatus._
import keycloakapi.KeycloakApiService
import org.scalatestplus.mockito.MockitoSugar
import play.api.inject.bind
import play.api.routing.Router
import play.api.test.Helpers._
import security.LWMRole._
import service.BlacklistApiService
import slick.dbio.Effect.Write
import slick.jdbc.PostgresProfile.api._

/** Lists who may call which route, so that no rule can change and no route can be added unnoticed. */
class RouteRolesSpec extends AccessSpec with MockitoSugar {

  private def user(id: String, status: UserStatus = EmployeeStatus) =
    UserDb(id, "last", "first", s"$id@mail", status, None, None)

  private val admin          = user("admin")
  private val employee       = user("employee")
  private val student        = user("student", StudentStatus)
  private val manager        = user("manager")
  private val courseEmployee = user("course-employee")
  private val assistant      = user("assistant", StudentStatus)
  private val otherManager   = user("other-manager")

  private val course      = CourseDb("course", "desc", "c1", manager.id, 1)
  private val otherCourse = CourseDb("other", "desc", "c2", otherManager.id, 1)

  private val everyone  = Set(admin, employee, student, manager, courseEmployee, assistant, otherManager)
  private val managers  = Set(admin, manager)
  private val students  = Set(admin, student, assistant)
  private val employees = everyone - student - assistant

  protected override def bindings =
    super.bindings ++ Seq(
      bind(classOf[KeycloakApiService]).toInstance(mock[KeycloakApiService]),
      bind(classOf[BlacklistApiService]).toInstance(mock[BlacklistApiService])
    )

  protected override def dependencies: DBIOAction[Unit, NoStream, Write] =
    DBIO.seq(
      TableQuery[RoleTable].forceInsertAll(AbstractDaoSpec.roles),
      TableQuery[UserTable].forceInsertAll(everyone),
      TableQuery[CourseTable].forceInsertAll(List(course, otherCourse)),
      TableQuery[AuthorityTable].forceInsertAll(
        List(
          AuthorityDb(admin.id, role(Admin)),
          AuthorityDb(employee.id, role(EmployeeRole)),
          AuthorityDb(student.id, role(StudentRole)),
          AuthorityDb(manager.id, role(EmployeeRole)),
          AuthorityDb(manager.id, role(CourseManager), Some(course.id)),
          AuthorityDb(courseEmployee.id, role(EmployeeRole)),
          AuthorityDb(courseEmployee.id, role(CourseEmployee), Some(course.id)),
          AuthorityDb(assistant.id, role(StudentRole)),
          AuthorityDb(assistant.id, role(CourseAssistant), Some(course.id)),
          AuthorityDb(otherManager.id, role(EmployeeRole)),
          AuthorityDb(otherManager.id, role(CourseManager), Some(otherCourse.id))
        )
      )
    )

  private val allowed: List[(Set[UserDb], String)] = List(
    everyone ->
      """GET /
        |GET /degrees/:id
        |GET /courses/:id
        |GET /rooms/:id
        |GET /semesters
        |GET /semesters/:id
        |GET /authorities
        |POST /users
        |GET /studentSearch/:s
        |GET /dashboard""".stripMargin,
    Set(admin) ->
      """PUT /degrees/:id
        |POST /courses
        |POST /rooms
        |PUT /rooms/:id
        |POST /semesters
        |PUT /semesters/:id
        |POST /blacklists
        |POST /blacklists/range
        |POST /blacklists/year/:year
        |PUT /blacklists/:id
        |GET /blacklists/year/:year
        |DELETE /blacklists/:id
        |POST /users/resolveByName
        |POST /users/byCampusIds
        |GET /users
        |GET /users/people
        |GET /labworks/:labwork/users/:user/buddies/:buddy
        |GET /users/:id
        |PUT /usersSync/:id
        |PUT /usersSync
        |PUT /service/mergeUsers
        |GET /service/duplicateUsers
        |GET /service/usersWithoutRegistrationId
        |PUT /query
        |GET /query/options""".stripMargin,
    employees ->
      """GET /degrees
        |GET /courses
        |GET /rooms
        |GET /blacklists
        |GET /blacklists/:id""".stripMargin,
    managers ->
      """PUT /courses/:id
        |POST /courses/:course/labworks
        |PUT /courses/:course/labworks/:id
        |GET /courses/:c/roles
        |POST /courses/:c/authorities
        |DELETE /courses/:c/authorities/:id
        |POST /courses/:c/labworkApplications
        |PUT /courses/:c/labworkApplications/:id
        |DELETE /courses/:c/labworkApplications/:id
        |GET /courses/:c/labworks/:l/labworkApplications/sheet
        |POST /courses/:c/scheduleEntries
        |GET /courses/:c/labworks/:l/scheduleEntries/preview
        |DELETE /courses/:c/labworks/:l/scheduleEntries
        |POST /courses/:c/timetables
        |PUT /courses/:c/timetables/:id
        |POST /courses/:c/timetables/:tid/blacklists
        |PUT /courses/:c/timetables/:tid/blacklists/:bid
        |DELETE /courses/:c/timetables/:tid/blacklists/:bid
        |POST /courses/:c/labworks/:l/reportCardEntries
        |POST /courses/:c/labworks/:l/reportCardEntries/extend
        |GET /courses/:c/labworks/:l/reportCardEntries/sheet
        |GET /courses/:c/labworks/:l/reportCardEntries/csv
        |GET /courses/:c/evaluationRules
        |PUT /courses/:c/evaluationRules
        |POST /courses/:c/evaluationRules/preview
        |POST /courses/:c/reportCardEvaluations
        |GET /courses/:c/labworks/:l/reportCardEvaluations/sheet
        |PUT /courses/:c/labworks/:l/reportCardEvaluations/:student
        |DELETE /courses/:c/labworks/:l/reportCardEvaluations/:student
        |POST /courses/:c/assignmentEntries
        |PUT /courses/:c/assignmentEntries/takeover
        |PUT /courses/:c/assignmentEntries/:id
        |DELETE /courses/:c/assignmentEntries/:id
        |GET /courses/:c/users
        |POST /courses/:c/mails
        |POST /courses/:c/labworks/:l/mails
        |PUT /courses/:c/insertIntoGroup
        |PUT /courses/:c/removeFromGroup
        |PUT /courses/:c/evaluateExplicit""".stripMargin,
    (managers + courseEmployee) ->
      """GET /courses/:c/labworks/:l/groups
        |GET /courses/:c/labworks/:l/groups/sheet
        |GET /courses/:c/labworks/:l/labworkApplications
        |GET /courses/:c/labworks/:l/labworkApplications/count
        |GET /courses/:c/labworks/:l/timetable
        |POST /courses/:c/reportCardReschedules
        |GET /courses/:c/labworks/:l/reportCardEvaluations
        |GET /courses/:c/labworks/:l/assignmentEntries
        |PUT /courses/:c/moveToGroup""".stripMargin,
    (managers + courseEmployee + assistant) ->
      """GET /courses/:course/labworks
        |GET /courses/:course/labworks/:id
        |GET /courses/:c/authorities
        |GET /courses/:c/labworks/:l/scheduleEntries
        |GET /courses/:c/scheduleEntries/:id
        |GET /courses/:c/labworks/:l/reportCardEntries/students
        |GET /courses/:c/labworks/:l/reportCardEntries/count
        |GET /courses/:c/reportCardEntries/scheduleEntry/:sid
        |GET /courses/:c/rescheduleCandidates/semesters/:sid
        |PUT /courses/:c/reportCardEntryTypes/:id
        |PUT /courses/:c/labworks/:l/reportCardEntryTypes
        |GET /courses/:c/users/students
        |GET /courses/:c/reportCardEntries/:id/annotations
        |POST /courses/:c/annotations
        |PUT /courses/:c/annotations/:id
        |DELETE /courses/:c/annotations/:id""".stripMargin,
    students ->
      """POST /labworkApplications
        |PUT /labworkApplications/:id
        |DELETE /labworkApplications/:id
        |GET /labworks/:l/reportCard
        |GET /users/buddies/:degree""".stripMargin
  )

  private val unknown = UUID.randomUUID.toString

  private val routes = allowed.flatMap { case (users, lines) => lines.linesIterator.map(_ -> users) }

  "The routes" should {
    "all be listed" in {
      val documented = app.injector.instanceOf[Router].documentation.map {
        case (method, path, _) =>
          s"$method ${path.replaceAll("\\$(\\w+)<[^>]+>", ":$1")}"
      }
      routes.map(_._1) should contain theSameElementsAs documented
    }

    "be open to the listed users only" in {
      val wrong = for {
        (route, users) <- routes
        Array(method, path) = route.split(" "): @unchecked
        uri                 = path
          .replaceFirst("/courses/:\\w+", s"/courses/${course.id}")
          .replace(":year", "2026")
          .replaceAll(":\\w+", unknown)
        user <- everyone
        // Without a body and with unknown ids, those who are allowed get an empty answer or a 400 or 404.
        code = status(send(user, method, s"$uri?semester=$unknown"))
        if (code != FORBIDDEN) != users(user) || Set(UNAUTHORIZED, CONFLICT)(code) || code >= INTERNAL_SERVER_ERROR
      } yield s"${user.campusId} $route $code"
      wrong shouldBe empty
    }
  }
}
