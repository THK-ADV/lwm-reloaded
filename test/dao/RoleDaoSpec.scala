package dao

import base.PostgresDbSpec
import database.helper.UserStatus._
import database.RoleDb
import security.LWMRole
import security.LWMRole._
import slick.dbio.Effect.Write
import slick.jdbc.PostgresProfile.api._

class RoleDaoSpec extends PostgresDbSpec {

  val dao   = app.injector.instanceOf(classOf[RoleDao])
  val roles = LWMRole.all.map(r => RoleDb(r.label))

  def studentRole = roles.find(_.label == StudentRole.label).get

  def employeeRole = roles.find(_.label == EmployeeRole.label).get

  def adminRole = roles.find(_.label == Admin.label).get

  "A RoleDaoSpec" should {

    "return role which matches user status" in {
      dao.roleOf(StudentStatus) shouldBe StudentRole
      dao.roleOf(EmployeeStatus) shouldBe EmployeeRole
      dao.roleOf(LecturerStatus) shouldBe EmployeeRole
    }
  }

  protected override def beforeAll(): Unit = {
    super.beforeAll()

    async(dao.createMany(roles))(_ => ())
  }

  protected override val dependencies: DBIOAction[Unit, NoStream, Write] = DBIO.seq()
}
