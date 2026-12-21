package dao

import base.PostgresDbSpec
import database.helper.UserStatus._
import database.RoleDb
import security.LWMRole
import security.LWMRole._
import slick.dbio.Effect.Write
import slick.jdbc.PostgresProfile.api._

class RoleDaoSpec extends PostgresDbSpec {

  import scala.concurrent.ExecutionContext.Implicits.global

  val dao   = app.injector.instanceOf(classOf[RoleDao])
  val roles = LWMRole.all.map(r => RoleDb(r.label))

  def studentRole = roles.find(_.label == StudentRole.label).get

  def employeeRole = roles.find(_.label == EmployeeRole.label).get

  def adminRole = roles.find(_.label == Admin.label).get

  "A RoleDaoSpec" should {

    "return role which matches user status" in {
      runAsyncSequence(
        dao.byRoleLabelQuery(dao.roleOf(StudentStatus).label).map(_.value shouldBe studentRole),
        dao.byRoleLabelQuery(dao.roleOf(EmployeeStatus).label).map(_.value shouldBe employeeRole),
        dao.byRoleLabelQuery(dao.roleOf(LecturerStatus).label).map(_.value shouldBe employeeRole)
      )
    }

    "return role which matches role label" in {
      runAsyncSequence(
        dao.byRoleLabelQuery(StudentRole.label).map(_.value shouldBe studentRole),
        dao.byRoleLabelQuery(EmployeeRole.label).map(_.value shouldBe employeeRole),
        dao.byRoleLabelQuery(Admin.label).map(_.value shouldBe adminRole)
      )
    }

    "not return role when not found" in {
      runAsyncSequence(
        dao.byRoleLabelQuery(God.label).map(_ shouldBe None),
        dao.byRoleLabelQuery("other").map(_ shouldBe None)
      )
    }
  }

  protected override def beforeAll(): Unit = {
    super.beforeAll()

    async(dao.createMany(roles))(_ => ())
  }

  protected override val dependencies: DBIOAction[Unit, NoStream, Write] = DBIO.seq()
}
