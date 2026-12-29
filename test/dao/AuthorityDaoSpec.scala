package dao

import java.time.LocalDateTime
import java.util.UUID

import dao.helper.NoEntityFound
import dao.helper.TableFilter
import database._
import database.helper.UserStatus._
import models._
import play.api.libs.json.Json
import security.CurrentUser
import security.Grant
import security.LWMRole._
import slick.dbio.Effect.Write

class AuthorityDaoSpec extends AbstractDaoSpec[AuthorityTable, AuthorityDb, Authority] {

  import AbstractDaoSpec._
  import slick.jdbc.PostgresProfile.api._
  import utils.date.DateTimeOps.LocalDateTimeConverter

  private def courseManager: RoleDb =
    roles.find(_.label == CourseManager.label).get

  private def employeeRole: RoleDb =
    roles.find(_.label == EmployeeRole.label).get

  private def studentRole: RoleDb = roles.find(_.label == StudentRole.label).get

  private def adminRole: RoleDb = roles.find(_.label == Admin.label).get

  "A AuthorityDaoSpec" should {

    "create the basic authority which matches the status of a user" in {
      val users = List(EmployeeStatus -> employeeRole, LecturerStatus -> employeeRole, StudentStatus -> studentRole)
        .map((status, role) => UserDb(s"cid-$status", "last", "first", "mail", status, None, None) -> role)

      runAsyncSequence(TableQuery[UserTable].forceInsertAll(users.map(_._1)))
      for ((user, role) <- users) {
        runAsyncSequence(dao.createBasicAuthorityFor(user))
        async(dao.get(List(TableFilter.userFilter(user.id))))(
          _.map(a => (a.role, a.course)) shouldBe Seq((role.id, None))
        )
      }
    }

    "delete authorities as long as the are not associated with a basic role" in {
      val student = UserDb(
        "cid-5",
        "last",
        "first",
        "mail",
        StudentStatus,
        None,
        None
      )
      val otherUser = UserDb(
        "cid-6",
        "last",
        "first",
        "mail",
        EmployeeStatus,
        None,
        None
      )
      val nonBasicRoles = roles.filter(r => r.label == CourseAssistant.label || r.label == CourseEmployee.label)
      val auths         = courses.take(2).zip(nonBasicRoles).map {
        case (course, role) => AuthorityDb(student.id, role.id, Some(course.id))
      }

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(otherUser, student)),
        dao.createBasicAuthorityFor(student),
        dao.tableQuery.forceInsertAll(auths)
      )

      async(dao.deleteFromCourse(auths.last.course.get, auths.head.id).failed)(_ => ())
      auths.foreach(a => async(dao.deleteFromCourse(a.course.get, a.id))(_ shouldBe a))

      async(dao.get(List(TableFilter.userFilter(student.id)), atomic = false)) { as =>
        as.map(_.asInstanceOf[Authority]).forall { a =>
          !auths.map(_.id).contains(a.id) &&
          a.role == roles.find(_.label == studentRole.label).get.id
        } shouldBe true
      }
    }

    "never delete an authority which is associated with a basic role" in {
      val student = UserDb(
        "cid-7",
        "last",
        "first",
        "mail",
        StudentStatus,
        None,
        None
      )
      val otherUser = UserDb(
        "cid-8",
        "last",
        "first",
        "mail",
        EmployeeStatus,
        None,
        None
      )
      val basicAuth =
        AuthorityDb(student.id, roles.find(_.label == studentRole.label).get.id)
      val course       = courses.head.id
      val nonBasicAuth = AuthorityDb(
        student.id,
        roles.find(_.label == CourseAssistant.label).get.id,
        Some(course)
      )

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(otherUser, student)),
        dao.tableQuery.forceInsertAll(List(basicAuth, nonBasicAuth))
      )

      async(dao.deleteFromCourse(course, nonBasicAuth.id))(
        _.role shouldBe nonBasicAuth.role
      )
      async(dao.deleteFromCourse(course, basicAuth.id).failed)(_ shouldBe NoEntityFound)
      async(dao.get(List(TableFilter.userFilter(student.id)), atomic = false))(
        _.size == 1
      )
    }

    "create course manager authority for a given course" in {
      val lecturer = UserDb(
        "cid-9",
        "last",
        "first",
        "mail",
        LecturerStatus,
        None,
        None
      )
      val course1 = CourseDb("course1", "course1", "course1", lecturer.id, 1)
      val course2 = CourseDb("course2", "course2", "course2", lecturer.id, 3)

      runAsyncSequence(
        TableQuery[UserTable].forceInsert(lecturer),
        TableQuery[CourseTable].forceInsertAll(List(course1, course2)),
        dao.createCourseManager(course1.id, lecturer.id),
        dao.createCourseManager(course2.id, lecturer.id)
      )
      async(dao.get(List(TableFilter.userFilter(lecturer.id))))(
        _.map(a => (a.role, a.course)) should contain theSameElementsAs
          List(course1, course2).map(c => (courseManager.id, Some(c.id)))
      )
    }

    "move the course manager grant of a replaced lecturer to the new one" in {
      def user(id: String)           = UserDb(s"transfer-$id", "last", "first", "mail", LecturerStatus, None, None)
      val Seq(previous, next, other) = Seq("previous", "next", "other").map(user)
      val course                     = CourseDb("transfer", "transfer", "transfer", previous.id, 1)
      val otherCourse                = CourseDb("transfer2", "transfer2", "transfer2", previous.id, 1)
      val kept                       = AuthorityDb(previous.id, courseManager.id, Some(otherCourse.id))

      def managers(c: CourseDb) =
        dao.tableQuery.filter(a => a.course === c.id && a.role === courseManager.id).map(_.user).result

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(previous, next, other)),
        TableQuery[CourseTable].forceInsertAll(List(course, otherCourse)),
        dao.tableQuery.forceInsertAll(List(AuthorityDb(previous.id, courseManager.id, Some(course.id)), kept)),
        dao.transferCourseManagerQuery(course.id, previous.id, next.id)
      )
      runAsync(managers(course))(_ shouldBe Seq(next.id))
      runAsync(managers(otherCourse))(_ shouldBe Seq(previous.id))

      // The new lecturer is already a course manager and the previous one is none.
      runAsyncSequence(dao.transferCourseManagerQuery(course.id, other.id, next.id))
      runAsync(managers(course))(_ shouldBe Seq(next.id))
    }

    "successfully return all authorities for a user's CampusID" in {
      val lecturer1 = UserDb(
        "prof1",
        "last",
        "first",
        "mail",
        LecturerStatus,
        None,
        None
      )
      val lecturer2 = UserDb(
        "prof2",
        "last",
        "first",
        "mail",
        LecturerStatus,
        None,
        None
      )
      val lecturer3 = UserDb(
        "prof3",
        "last",
        "first",
        "mail",
        LecturerStatus,
        None,
        None
      )
      val auths = List(
        AuthorityDb(lecturer1.id, employeeRole.id),
        AuthorityDb(lecturer1.id, adminRole.id),
        AuthorityDb(lecturer2.id, employeeRole.id),
        AuthorityDb(lecturer3.id, employeeRole.id)
      )

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(
          List(lecturer1, lecturer2, lecturer3)
        ),
        DBIO.sequence(auths.map(dao.createQuery))
      )

      async(dao.currentUser(lecturer1.campusId.toUpperCase)) { user =>
        user.value.id shouldBe lecturer1.id
        user.value.grants should contain theSameElementsAs List(
          Grant(EmployeeRole.label, None),
          Grant(Admin.label, None)
        )
      }
      async(dao.currentUser(lecturer2.campusId))(
        _ shouldBe Some(CurrentUser(lecturer2.id, Seq(Grant(EmployeeRole.label, None)), isStaff = true))
      )
    }

    "return the lecturer's last name only with a user's own course authorities" in {
      val lecturer  = UserDb("lecturer-cid", "Lovelace", "Ada", "mail", LecturerStatus, None, None)
      val assistant = UserDb("assistant-cid", "Hopper", "Grace", "mail", EmployeeStatus, None, None)
      val course    = CourseDb("Mathematik 1", "", "MA1", lecturer.id, 1)
      val role      = roles.find(_.label == CourseEmployee.label).get

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(lecturer, assistant)),
        TableQuery[CourseTable].forceInsert(course),
        dao.createQuery(AuthorityDb(assistant.id, employeeRole.id)),
        dao.createQuery(AuthorityDb(assistant.id, role.id, Some(course.id)))
      )

      val ownCourse =
        Json.obj("id" -> course.id, "abbreviation" -> "MA1", "lecturerLastname" -> "Lovelace")
      def courses(json: RawJson) = (Json.parse(json.value) \\ "course").toList

      async(dao.ofUser(assistant.id))(courses(_) shouldBe List(ownCourse))
      runAsync(dao.loginAuthorities(assistant.id))(courses(_) shouldBe List(ownCourse))
      async(dao.ofCourse(course.id))(courses(_) shouldBe List(Json.obj("id" -> course.id, "abbreviation" -> "MA1")))
    }

    "resolve different CampusIDs independently when a system id occurs twice" in {
      val first =
        UserDb("cid-first", "", "", "", EmployeeStatus, None, None, id = new UUID(0, 1))
      val second = first.copy(campusId = "cid-second", id = new UUID(0, 2))

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(second, first)),
        sqlu"""update "USERS" set "SYSTEM_ID" = 'twice' where "CAMPUS_ID" in ('cid-first', 'cid-second')""",
        dao.createQuery(AuthorityDb(second.id, adminRole.id)),
        dao.createQuery(AuthorityDb(first.id, employeeRole.id))
      )

      async(dao.currentUser(first.campusId))(
        _ shouldBe Some(CurrentUser(first.id, Seq(Grant(EmployeeRole.label, None)), isStaff = true))
      )
      async(dao.currentUser("twice"))(_ shouldBe None)
      async(dao.currentUser(second.campusId))(
        _ shouldBe Some(CurrentUser(second.id, Seq(Grant(Admin.label, None)), isStaff = true))
      )
    }

    "keep inactive accounts out of CampusID authorization" in {
      val active   = employees.head.copy(campusId = "active-cid", id = UUID.randomUUID)
      val inactive = active.copy(
        campusId = "inactive-cid",
        id = UUID.randomUUID,
        disabledAt = Some(active.lastModified)
      )
      val course = courses.head.id
      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(active, inactive)),
        dao.tableQuery.forceInsertAll(
          List(
            AuthorityDb(inactive.id, adminRole.id),
            AuthorityDb(active.id, employeeRole.id),
          )
        )
      )

      async(dao.currentUser(inactive.campusId).failed)(_ shouldBe AuthorityDao.DisabledUser)
      async(dao.currentUser(active.campusId))(
        _ shouldBe Some(CurrentUser(active.id, Seq(Grant(EmployeeRole.label, None)), isStaff = true))
      )
      async(dao.ofCourse(course))(_.value shouldBe "[]")
      async(dao.ofUser(active.id))(_.value should not include courseManager.label)
      runAsyncSequence(
        TableQuery[UserTable].filter(_.id === active.id).map(_.disabledAt).update(Some(active.lastModified))
      )
      async(dao.currentUser(active.campusId).failed)(_ shouldBe AuthorityDao.DisabledUser)
    }

    "keep the selected account even if only its duplicate has a correctly scoped grant" in {
      val first  = UserDb("legacy1", "", "", "", StudentStatus, None, None)
      val second = first.copy(campusId = "legacy2", id = UUID.randomUUID)
      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(first, second)),
        sqlu"""update "USERS" set "SYSTEM_ID" = 'same' where "CAMPUS_ID" in ('legacy1', 'legacy2')""",
        dao.tableQuery.forceInsertAll(
          List(AuthorityDb(first.id, studentRole.id, Some(courses.head.id)), AuthorityDb(second.id, adminRole.id))
        )
      )

      async(dao.currentUser(first.campusId))(_ shouldBe Some(CurrentUser(first.id, Seq.empty, isStaff = false)))
      async(dao.currentUser(second.campusId))(
        _ shouldBe Some(CurrentUser(second.id, Seq(Grant(Admin.label, None)), isStaff = false))
      )
    }

    "distinguish a known user without valid authorities from an unknown user" in {
      val user      = UserDb("no-grants", "", "", "", EmployeeStatus, None, None)
      val authority = AuthorityDb(user.id, employeeRole.id)

      runAsyncSequence(
        TableQuery[UserTable].forceInsert(user),
        dao.createQuery(authority),
        dao.deleteSingle(authority.id)
      )

      async(dao.currentUser(user.campusId))(_ shouldBe Some(CurrentUser(user.id, Seq.empty, isStaff = true)))
      async(dao.currentUser("unknown"))(_ shouldBe None)
    }
  }

  protected override val dbEntity: AuthorityDb = authorities.head

  protected override val invalidDuplicateOfDbEntity: AuthorityDb =
    dbEntity.copy(id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: AuthorityDb =
    dbEntity.copy(role = UUID.randomUUID)

  protected override val validUpdateOnDbEntity: AuthorityDb =
    dbEntity.copy(lastModified = LocalDateTime.now.plusDays(1).timestamp)

  protected override val dbEntities: List[AuthorityDb] = authorities.tail

  protected override val dependencies: DBIOAction[Unit, NoStream, Write] =
    DBIO.seq(
      TableQuery[UserTable].forceInsertAll(employees),
      TableQuery[RoleTable].forceInsertAll(roles),
      TableQuery[CourseTable].forceInsertAll(courses)
    )

  protected override def name: String = "authority"

  protected override val dao: AuthorityDao =
    app.injector.instanceOf(classOf[AuthorityDao])
}
