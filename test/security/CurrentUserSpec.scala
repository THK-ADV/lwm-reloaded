package security

import java.util.UUID

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import security.LWMRole._

class CurrentUserSpec extends AnyWordSpec with Matchers {

  private val course1 = UUID.randomUUID
  private val course2 = UUID.randomUUID

  private def user(grants: (LWMRole, Option[UUID])*) =
    CurrentUser(UUID.randomUUID, grants.map((role, course) => Grant(role.label, course)), isStaff = false)

  "A CurrentUser" should {

    "be authorized for everything as an admin, except for what is reserved for god" in {
      val admin = user(Admin -> None)

      LWMRole.all.forall(role => admin.isAuthorized(Some(UUID.randomUUID), List(role))) shouldBe true
      admin.isAuthorized(None, List.empty) shouldBe true
      user(LWMRole.all.map(_ -> None)*).isAuthorized(None, List(God)) shouldBe false
    }

    "be authorized by basic roles and by roles within the requested course only" in {
      val employee = user(
        EmployeeRole    -> None,
        CourseEmployee  -> Some(course1),
        CourseAssistant -> Some(course2)
      )

      employee.isAuthorized(None, List(EmployeeRole, StudentRole)) shouldBe true
      employee.isAuthorized(Some(course1), List(CourseEmployee)) shouldBe true
      employee.isAuthorized(Some(course1), List(EmployeeRole, CourseEmployee)) shouldBe true
      employee.isAuthorized(Some(course2), List(CourseEmployee, CourseAssistant)) shouldBe true
      employee.isAuthorized(Some(course2), List(EmployeeRole, CourseEmployee)) shouldBe false
      employee.isAuthorized(Some(UUID.randomUUID), List(CourseEmployee, CourseAssistant)) shouldBe false
      employee.isAuthorized(None, List(StudentRole)) shouldBe false
      employee.isAuthorized(None, List(CourseEmployee)) shouldBe false
      employee.isAuthorized(Some(course1), List(Admin)) shouldBe false
      employee.isAuthorized(Some(course1), List.empty) shouldBe false
      user().isAuthorized(None, List(StudentRole)) shouldBe false
    }

    "ignore basic roles with a course and course roles without a course" in {
      val invalid = user(Admin -> Some(course1), EmployeeRole -> Some(course1), CourseManager -> None)
      invalid.isAuthorized(None, List(Admin)) shouldBe false
      invalid.isAuthorized(Some(course1), List(Admin, EmployeeRole)) shouldBe false
      invalid.isAuthorized(Some(course2), List(CourseManager)) shouldBe false
      invalid.isAuthorized(None, List(CourseManager)) shouldBe false
      invalid.courses shouldBe empty
    }

    "know the courses without duplicates" in {
      user(EmployeeRole -> None, CourseEmployee -> Some(course1), CourseManager -> Some(course1)).courses shouldBe
        Seq(course1)
    }
  }
}
