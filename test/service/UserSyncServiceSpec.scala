package service

import java.util.concurrent.atomic.AtomicInteger
import java.util.UUID

import scala.concurrent.duration.DurationInt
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
import org.apache.pekko.pattern.after as delayed
import play.api.libs.json.JsError
import play.api.libs.json.JsResult
import play.api.libs.json.JsSuccess
import play.api.libs.ws.WSClient

class UserSyncServiceSpec extends PostgresDbSpec {

  import profile.api._

  val service = app.injector.instanceOf(classOf[UserSyncService])

  private val userDao      = app.injector.instanceOf(classOf[UserDao])
  private val authorityDao = app.injector.instanceOf(classOf[AuthorityDao])
  private val degree       = DegreeDb("Media Computer Science", "MI")

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(TableQuery[DegreeTable] += degree)

  /** Stands in for Keycloak and records how many users are fetched at the same time. */
  private class FakeKeycloak(respond: String => Future[JsResult[KeycloakUser]])
      extends KeycloakApiService(
        KeycloakApiConfig(KeycloakRealm("", "", ""), "", ""),
        app.injector.instanceOf(classOf[WSClient]),
        ec
      ) {
    private val running = new AtomicInteger
    val mostAtOnce      = new AtomicInteger

    override def fetchUser(campusId: String): Future[JsResult[KeycloakUser]] = {
      mostAtOnce.accumulateAndGet(running.incrementAndGet(), math.max)
      delayed(20.millis)(respond(campusId))(using app.actorSystem)
        .andThen(_ => running.decrementAndGet())
    }
  }

  private def syncWith(keycloak: KeycloakApiService) =
    new UserSyncService(keycloak, userDao, app.injector.instanceOf(classOf[DegreeDao]), ec, materializer)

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
      val accounts = userDao.syncAccounts().futureValue
      accounts shouldBe empty
      async(sync.fetchAndUpdateUsers(accounts))(_ shouldBe UserSyncService.Summary(0, 0))
      async(sync.fetchUpdatedUser(old.toUniqueEntity).failed)(_ shouldBe an[IllegalArgumentException])
      keycloak.mostAtOnce.get shouldBe 0

      val fresh = old.copy(campusId = "new-cid", id = UUID.randomUUID)
      runAsyncSequence(TableQuery[UserTable].forceInsert(fresh))
      userDao.syncAccounts().futureValue shouldBe Seq(fresh.id -> fresh.campusId)
      async(userDao.getByCampusIds(Seq("???", "NEW-CID")))(_ shouldBe Seq(fresh.toUniqueEntity))
    }

    "reject an unconfigured batch before accepting the job" in {
      async(service.startSync().failed)(_ shouldBe an[IllegalStateException])
    }

    "update a student by CampusID and keep the original CampusID and UUID" in {
      val stu    = Student("Cid1", "last", "first", "mail", "1", UUID.randomUUID())
      val latest = KeycloakUser("kf1", "kl1", "ke1", "cid1", StudentStatus, List("MIB"), Some("002"))
      val user   = service.update(stu.id, stu.campusId, JsSuccess(latest))(Map("mi" -> degree.id)).toUniqueEntity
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
      service.update(employee.id, employee.campusId, JsSuccess(latest))(Map.empty).toUniqueEntity shouldBe
        employee.copy(firstname = "new", lastname = "name", email = "email")
      service
        .update(employee.id, employee.campusId, JsSuccess(latest.copy(status = LecturerStatus)))(Map.empty)
        .toUniqueEntity shouldBe
        Lecturer("cid1", "name", "new", "email", employee.id)
    }

    "reject mismatched CampusIDs and invalid responses" in {
      val user  = Employee("cid1", "last", "first", "mail", UUID.randomUUID())
      val other = KeycloakUser("first", "last", "mail", "gm", EmployeeStatus, Nil, None)
      an[IllegalArgumentException] should be thrownBy service.update(user.id, user.campusId, JsSuccess(other))(
        Map.empty
      )
      an[IllegalArgumentException] should be thrownBy service.update(user.id, user.campusId, JsError("parsing error"))(
        Map.empty
      )
    }

    "use Sonstiges for an unknown program, and reject missing student numbers" in {
      val student = Student("cid", "last", "first", "mail", "1", UUID.randomUUID())
      val latest  = KeycloakUser("first", "last", "mail", "cid", StudentStatus, List("D1"), Some("2"))
      val ids     = Map("sonstiges" -> degree.id)
      service.update(student.id, student.campusId, JsSuccess(latest))(ids).enrollment shouldBe Some(degree.id)
      an[IllegalArgumentException] should be thrownBy service.update(
        student.id,
        student.campusId,
        JsSuccess(latest.copy(registrationId = None))
      )(ids)
    }

    "accept only supported bachelor abbreviations during sync even when other LWM degrees exist" in {
      val catalog = List("ai", "mi", "itm", "wi", "em", "ti", "vb", "mim", "ds", "sonstiges")
        .map(code => code -> UUID.randomUUID())
        .toMap
      val id                       = UUID.randomUUID()
      def enrollment(code: String) = {
        val profile = KeycloakUser("First", "Last", "mail", "cid", StudentStatus, List(code), Some("001"))
        service.update(id, "cid", JsSuccess(profile))(catalog).enrollment
      }

      for (
        (code, expected) <- List(
          "INF" -> "ai",
          "AI"  -> "ai",
          "Mi"  -> "mi",
          "ITM" -> "itm",
          "WI"  -> "wi",
          "MIM" -> "mim",
          "DSS" -> "ds"
        )
      ) {
        withClue(code)(enrollment(code) shouldBe Some(catalog(expected)))
      }
      for (code <- List("ING", "EM", "TI", "VB", "WIV")) {
        withClue(code)(enrollment(code) shouldBe Some(catalog("sonstiges")))
      }
    }

    "update all users with few requests at once and continue after a failure" in {
      val students = (0 until 20).toList.map { i =>
        UserDb(s"cid$i", "last", "first", "mail", StudentStatus, Some("1"), Some(degree.id))
      }
      val keycloak = new FakeKeycloak({
        case "cid3" => Future.failed(new Throwable("timeout"))
        case "cid4" => Future.successful(JsError("no user"))
        case id     =>
          Future.successful(
            JsSuccess(KeycloakUser("new first", "new last", "new mail", id, StudentStatus, List("MIB"), Some("2")))
          )
      })
      runAsyncSequence(TableQuery[UserTable] ++= students)

      val users = students.map(s => s.id -> s.campusId)
      async(syncWith(keycloak).fetchAndUpdateUsers(users))(_ shouldBe UserSyncService.Summary(updated = 18, failed = 2))

      keycloak.mostAtOnce.get should ((be > 1).and(be <= 4))
      runAsync(TableQuery[UserTable].filter(_.id.inSet(students.map(_.id))).result) { stored =>
        val (failed, updated) = stored.partition(u => Set("cid3", "cid4").contains(u.campusId))
        failed.map(_.lastname).toSet shouldBe Set("last")
        updated.map(u => (u.lastname, u.registrationId.value)).toSet shouldBe Set(("new last", "2"))
        updated.flatMap(_.enrollment).toSet shouldBe Set(degree.id)
      }
    }

    "only preview the changes of a single user" in {
      val employee = UserDb("cid", "last", "first", "mail", EmployeeStatus, None, None)
      val keycloak = new FakeKeycloak(id =>
        Future.successful(JsSuccess(KeycloakUser("first", "new last", "mail", id, EmployeeStatus, Nil, None)))
      )
      runAsyncSequence(TableQuery[UserTable] += employee)

      async(syncWith(keycloak).fetchUpdatedUser(employee.toUniqueEntity)) { result =>
        result.previous shouldBe employee.toUniqueEntity
        result.updated.lastname shouldBe "new last"
      }
      async(userDao.getSingle(employee.id, atomic = false))(_.value.lastname shouldBe "last")
    }
  }
}
