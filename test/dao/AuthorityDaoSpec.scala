package dao

import java.util.UUID

import base.PostgresDbSpec
import dao.helper.NoEntityFound
import database._
import database.helper.UserStatus
import database.helper.UserStatus._
import models.RawJson
import play.api.libs.json.JsArray
import play.api.libs.json.Json
import security.CurrentUser
import security.Grant
import security.LWMRole
import security.LWMRole._

final class AuthorityDaoSpec extends PostgresDbSpec {

  import profile.api._

  private val dao   = app.injector.instanceOf(classOf[AuthorityDao])
  private val roles = LWMRole.all.map(r => r.label -> RoleDb(r.label)).toMap

  private def role(role: LWMRole) = roles(role.label).id

  private def user(id: String, status: UserStatus = EmployeeStatus) =
    UserDb(id, "last", "first", "mail", status, None, None)

  private val lecturer                  = user("lecturer", LecturerStatus).copy(lastname = "Lovelace")
  private val List(course, otherCourse) =
    List("MA1", "MA2").map(l => CourseDb(l, "", l, lecturer.id, 1)): @unchecked

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(
      TableQuery[RoleTable] ++= roles.values,
      TableQuery[UserTable] += lecturer,
      TableQuery[CourseTable] ++= List(course, otherCourse)
    )

  private def insert(users: UserDb*)(authorities: AuthorityDb*): Unit =
    runAsyncSequence(TableQuery[UserTable] ++= users, dao.tableQuery ++= authorities)

  private def authoritiesOf(user: UserDb) =
    dao.tableQuery.filter(_.user === user.id).map(a => (a.role, a.course)).result

  "An AuthorityDao" should {

    "create the basic authority that belongs to the status of a user" in {
      for (
        (status, basic) <- List(
          EmployeeStatus -> EmployeeRole,
          LecturerStatus -> EmployeeRole,
          StudentStatus  -> StudentRole
        )
      ) {
        val u = user(s"new-$status", status)
        insert(u)()
        runAsyncSequence(dao.createBasicAuthorityFor(u))
        runAsync(authoritiesOf(u))(_ shouldBe Seq((role(basic), None)))
      }
    }

    "delete course authorities within their course only, and never a basic one" in {
      val student = user("delete", StudentStatus)
      val basic   = AuthorityDb(student.id, role(StudentRole))
      val granted = List(
        AuthorityDb(student.id, role(CourseAssistant), Some(course.id)),
        AuthorityDb(student.id, role(CourseEmployee), Some(otherCourse.id))
      )
      insert(student)(basic :: granted*)

      async(dao.deleteFromCourse(otherCourse.id, granted.head.id).failed)(_ => ())
      async(dao.deleteFromCourse(course.id, basic.id).failed)(_ shouldBe NoEntityFound)
      granted.foreach(a => async(dao.deleteFromCourse(a.course.value, a.id))(_ shouldBe a))
      runAsync(authoritiesOf(student))(_ shouldBe Seq((basic.role, None)))
    }

    "move the course manager grant of a replaced lecturer to the new one" in {
      val List(previous, next, other) = List("previous", "next", "other").map(user(_, LecturerStatus)): @unchecked
      def managers(c: CourseDb)       =
        dao.tableQuery.filter(a => a.course === c.id && a.role === role(CourseManager)).map(_.user).result
      insert(previous, next, other)()
      runAsyncSequence(
        List(course, otherCourse).map(c => dao.createCourseManager(c.id, previous.id))*
      )

      runAsyncSequence(dao.transferCourseManagerQuery(course.id, previous.id, next.id))
      runAsync(managers(course))(_ shouldBe Seq(next.id))
      runAsync(managers(otherCourse))(_ shouldBe Seq(previous.id))

      // The new lecturer is already a course manager and the previous one is none.
      runAsyncSequence(dao.transferCourseManagerQuery(course.id, other.id, next.id))
      runAsync(managers(course))(_ shouldBe Seq(next.id))
    }

    "return the valid grants of a CampusID" in {
      val admin   = user("Admin")
      val student = user("student", StudentStatus)
      insert(admin, student)(
        AuthorityDb(admin.id, role(EmployeeRole)),
        AuthorityDb(admin.id, role(Admin)),
        AuthorityDb(admin.id, role(CourseManager), Some(course.id)),
        // legacy grants
        AuthorityDb(student.id, role(StudentRole), Some(course.id)),
        AuthorityDb(student.id, role(EmployeeRole)),
        AuthorityDb(student.id, role(CourseManager))
      )

      async(dao.currentUser("aDMIN")) { result =>
        result.value.id shouldBe admin.id
        result.value.isStaff shouldBe true
        result.value.grants should contain theSameElementsAs List(
          Grant(EmployeeRole.label, None),
          Grant(Admin.label, None),
          Grant(CourseManager.label, Some(course.id))
        )
      }
      async(dao.currentUser("student"))(_ shouldBe Some(CurrentUser(student.id, Seq.empty, isStaff = false)))
      async(dao.currentUser("unknown"))(_ shouldBe None)
      async(dao.ofUser(student.id))(_.value shouldBe "[]")
    }

    "return the lecturer's last name with every course authority" in {
      val assistant = user("assistant")
      insert(assistant)(
        AuthorityDb(assistant.id, role(EmployeeRole)),
        AuthorityDb(assistant.id, role(CourseEmployee), Some(course.id))
      )

      val expected               = Json.obj("id" -> course.id, "abbreviation" -> "MA1", "lecturerLastname" -> "Lovelace")
      def courses(json: RawJson) = (Json.parse(json.value) \\ "course").toSet

      async(dao.ofUser(assistant.id))(courses(_) shouldBe Set(expected))
      runAsync(dao.loginAuthorities(assistant.id))(courses(_) shouldBe Set(expected))
      async(dao.ofCourse(course.id))(courses(_) shouldBe Set(expected))
    }

    "keep inactive accounts out of every read" in {
      val member = user("leaving")
      insert(member)(
        AuthorityDb(member.id, role(EmployeeRole)),
        AuthorityDb(member.id, role(CourseEmployee), Some(otherCourse.id))
      )
      def count(json: RawJson) = Json.parse(json.value).as[JsArray].value.size
      async(dao.ofUser(member.id))(count(_) shouldBe 2)
      async(dao.ofCourse(otherCourse.id))(_.value should include(member.id.toString))

      runAsyncSequence(
        TableQuery[UserTable].filter(_.id === member.id).map(_.disabledAt).update(Some(member.lastModified))
      )
      async(dao.currentUser(member.campusId).failed)(_ shouldBe AuthorityDao.DisabledUser)
      async(db.run(dao.loginAuthorities(member.id)).failed)(_ shouldBe AuthorityDao.MissingAccess)
      async(dao.ofUser(member.id))(count(_) shouldBe 0)
      async(dao.ofCourse(otherCourse.id))(_.value should not include member.id.toString)
    }
  }
}
