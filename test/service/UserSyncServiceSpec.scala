package service

import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.{ global => ec }
import scala.concurrent.Future

import auth.KeycloakRealm
import base.PostgresDbSpec
import database.helper.UserStatus.LecturerStatus
import dao.AuthorityDao
import dao.DegreeDao
import dao.UserDao
import database.helper.UserStatus.EmployeeStatus
import database.helper.UserStatus.StudentStatus
import database.DegreeDb
import database.DegreeTable
import database.UserDb
import database.UserTable
import keycloakapi.KeycloakApiConfig
import keycloakapi.KeycloakApiService
import keycloakapi.KeycloakUser
import models.Employee
import models.Lecturer
import models.Student
import play.api.libs.ws.WSClient

class UserSyncServiceSpec extends PostgresDbSpec {

  import profile.api._

  val service = app.injector.instanceOf(classOf[UserSyncService])

  private val userDao      = app.injector.instanceOf(classOf[UserDao])
  private val authorityDao = app.injector.instanceOf(classOf[AuthorityDao])
  private val degree       = DegreeDb("Media Computer Science", "MI")

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(TableQuery[DegreeTable] += degree)

  private class FakeKeycloak(respond: String => Future[KeycloakUser])
      extends KeycloakApiService(
        KeycloakApiConfig(KeycloakRealm("", "", ""), "", ""),
        app.injector.instanceOf(classOf[WSClient]),
        ec
      ) {
    override def fetchUser(campusId: String): Future[KeycloakUser] = respond(campusId)
  }

  private def syncWith(keycloak: KeycloakApiService) =
    new UserSyncService(keycloak, userDao, app.injector.instanceOf(classOf[DegreeDao]), ec)

  "A UserSyncServiceSpec" should {
    "keep unlinked accounts readable but out of login, CampusID selection and Keycloak synchronization" in {
      val old      = UserDb("???", "Last", "First", "mail", EmployeeStatus, None, None)
      val keycloak = new FakeKeycloak(_ => Future.failed(new AssertionError("unexpected lookup")))
      val sync     = syncWith(keycloak)
      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(old, old.copy(id = UUID.randomUUID)))
      )
      runAsync(sql"""select count(*) from "USERS" where "CAMPUS_ID" is null""".as[Int].head)(_ shouldBe 2)
      async(userDao.getSingle(old.id, atomic = false))(_.value shouldBe old.toUniqueEntity)
      async(authorityDao.currentUser("???"))(_ shouldBe None)
      val incomplete = old.copy(id = UUID.randomUUID, status = StudentStatus)
      runAsyncSequence(TableQuery[UserTable].forceInsert(incomplete))
      async(sync.fetchAndUpdateUser(old.toUniqueEntity).failed)(_ shouldBe an[IllegalArgumentException])
    }

    "reject a sync without a configured service account" in {
      async(service.fetchAndUpdateUser(Employee("cid", "", "", "", UUID.randomUUID)).failed)(
        _ shouldBe an[IllegalStateException]
      )
    }

    "update a student by CampusID and keep the original CampusID and UUID" in {
      val stu    = Student("Cid1", "last", "first", "mail", "1", UUID.randomUUID())
      val latest = KeycloakUser("kf1", "kl1", "ke1", "cid1", StudentStatus, List("MIB"), Some("002"))
      val user   = service.update(stu.id, stu.campusId, latest)(Map("mi" -> degree.id)).toUniqueEntity
      user shouldBe stu.copy(
        firstname = "kf1",
        lastname = "kl1",
        email = "ke1",
        registrationId = "002",
        enrollment = degree.id
      )
    }

    "apply both employee and professor profiles and ignore student attributes for staff" in {
      val employee = Employee("cid1", "last", "first", "mail", UUID.randomUUID())
      val latest   = KeycloakUser("new", "name", "email", "cid1", EmployeeStatus, Nil, None)
      service.update(employee.id, employee.campusId, latest)(Map.empty).toUniqueEntity shouldBe
        employee.copy(firstname = "new", lastname = "name", email = "email")
      service
        .update(employee.id, employee.campusId, latest.copy(status = LecturerStatus))(Map.empty)
        .toUniqueEntity shouldBe
        Lecturer("cid1", "name", "new", "email", employee.id)
    }

    "reject mismatched CampusIDs" in {
      val user  = Employee("cid1", "last", "first", "mail", UUID.randomUUID())
      val other = KeycloakUser("first", "last", "mail", "gm", EmployeeStatus, Nil, None)
      an[IllegalArgumentException] should be thrownBy service.update(user.id, user.campusId, other)(
        Map.empty
      )
    }

    "update a single user and return both states" in {
      val employee = UserDb("cid", "last", "first", "mail", EmployeeStatus, None, None)
      val keycloak = new FakeKeycloak(id =>
        Future.successful(KeycloakUser("first", "new last", "mail", id, EmployeeStatus, Nil, None))
      )
      runAsyncSequence(TableQuery[UserTable] += employee)

      async(syncWith(keycloak).fetchAndUpdateUser(employee.toUniqueEntity)) { result =>
        result.previous shouldBe employee.toUniqueEntity
        result.updated.lastname shouldBe "new last"
      }
      async(userDao.getSingle(employee.id, atomic = false))(_.value.lastname shouldBe "new last")
    }
  }
}
