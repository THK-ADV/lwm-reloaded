package service

import java.util.concurrent.atomic.AtomicInteger
import java.util.UUID

import scala.concurrent.duration.DurationInt
import scala.concurrent.ExecutionContext.Implicits.{ global => ec }
import scala.concurrent.Future

import base.PostgresDbSpec
import dao.DegreeDao
import dao.UserDao
import database.helper.LdapUserStatus.EmployeeStatus
import database.helper.LdapUserStatus.StudentStatus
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

  private val userDao = app.injector.instanceOf(classOf[UserDao])
  private val degree  = DegreeDb("Media Computer Science", "MI")

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(TableQuery[DegreeTable] += degree)

  /** Stands in for Keycloak and records how many users are fetched at the same time. */
  private class FakeKeycloak(respond: String => Future[JsResult[KeycloakUser]])
      extends KeycloakApiService(KeycloakApiConfig("", "", "", ""), app.injector.instanceOf(classOf[WSClient]), ec) {
    private val running = new AtomicInteger
    val mostAtOnce      = new AtomicInteger

    override def fetchUser[A](user: A)(username: A => String): Future[(A, JsResult[KeycloakUser])] = {
      mostAtOnce.accumulateAndGet(running.incrementAndGet(), math.max)
      delayed(20.millis)(respond(username(user)))(using app.actorSystem)
        .map(user -> _)
        .andThen(_ => running.decrementAndGet())
    }
  }

  private def syncWith(keycloak: KeycloakApiService) =
    new UserSyncService(keycloak, userDao, app.injector.instanceOf(classOf[DegreeDao]), ec, materializer)

  "A UserSyncServiceSpec" should {
    "update an existing student by its keycloak representation" in {
      val enrollment = UUID.randomUUID()
      val stu        = Student("lec", "cid1", "sl1", "sf1", "se1", "sr1", enrollment)
      val k1         = KeycloakUser(
        "kf1",
        "kl1",
        "ke1",
        "lec",
        "cid2",
        Some("D1"),
        Some("kr1")
      )
      val res =
        service.update(stu, JsSuccess(k1))(_ => Some(enrollment))
      val user = res.value.asInstanceOf[Student]
      user.id shouldBe stu.id
      user.systemId shouldBe stu.systemId
      user.firstname shouldBe k1.firstname
      user.lastname shouldBe k1.lastname
      user.email shouldBe k1.email
      user.registrationId shouldBe k1.registrationId.value
      user.enrollment shouldBe enrollment
    }

    "update an existing employee by its keycloak representation" in {
      val emp  = Employee("e1", "cid1", "el1", "ef1", "ee1", UUID.randomUUID())
      val k1   = KeycloakUser("kf1", "kl1", "ke1", "e1", "cid1", None, None)
      val res  = service.update(emp, JsSuccess(k1))(_ => None)
      val user = res.value.asInstanceOf[Employee]
      user.id shouldBe emp.id
      user.systemId shouldBe emp.systemId
      user.firstname shouldBe k1.firstname
      user.lastname shouldBe k1.lastname
      user.email shouldBe k1.email
    }

    "update an existing lecturer by its keycloak representation" in {
      val lec  = Lecturer("l1", "cid1", "ll1", "lf1", "le1", UUID.randomUUID())
      val k1   = KeycloakUser("kf1", "kl1", "ke1", "l1", "cid1", None, None)
      val res  = service.update(lec, JsSuccess(k1))(_ => None)
      val user = res.value.asInstanceOf[Lecturer]
      user.id shouldBe lec.id
      user.systemId shouldBe lec.systemId
      user.firstname shouldBe k1.firstname
      user.lastname shouldBe k1.lastname
      user.email shouldBe k1.email
    }

    "not update an existing user if there is an id miss match" in {
      val s1  = Employee("e1", "cid1", "el1", "ef1", "ee1", UUID.randomUUID())
      val k1  = KeycloakUser("kf1", "kl1", "ke1", "k1", "cid1", None, None)
      val res = service.update(s1, JsSuccess(k1))(_ => None)
      res.left.value.startsWith("user miss match") shouldBe true
    }

    "not update an existing user if there is a parsing error" in {
      val user = Employee("e1", "cid1", "el1", "ef1", "ee1", UUID.randomUUID())
      val res  =
        service.update(user, JsError("parsing error"))(_ => None)
      res.left.value.contains("parsing error") shouldBe true
    }

    "not update an existing student if the enrollment is unknown" in {
      val enrollment = UUID.randomUUID()
      val stu        = Student("lec", "cid1", "sl1", "sf1", "se1", "sr1", enrollment)
      val k1         = KeycloakUser(
        "kf1",
        "kl1",
        "ke1",
        "lec",
        "cid1",
        Some("D1"),
        Some("kr1")
      )
      val res =
        service.update(stu, JsSuccess(k1))(_ => None)
      res.left.value shouldBe "no degree found for D1"
    }

    "not update an existing student if enrollment or registrationId is missing" in {
      val enrollment = UUID.randomUUID()
      val stu        = Student("lec", "cid1", "sl1", "sf1", "se1", "sr1", enrollment)
      val k1         = KeycloakUser("kf1", "kl1", "ke1", "lec", "cid1", None, None)
      val res        =
        service.update(stu, JsSuccess(k1))(_ => Some(enrollment))
      res.left.value shouldBe "student must have a registration id and an enrollment"
    }

    "update all users with few requests at once and continue after a failure" in {
      val students = (0 until 20).toList.map { i =>
        UserDb(s"stu$i", "cid", "last", "first", "mail", StudentStatus, Some("1"), Some(degree.id))
      }
      val keycloak = new FakeKeycloak({
        case "stu3" => Future.failed(new Throwable("timeout"))
        case "stu4" => Future.successful(JsError("no user"))
        case id     =>
          Future.successful(
            JsSuccess(KeycloakUser("new first", "new last", "new mail", id, "cid", Some("mi"), Some("2")))
          )
      })
      runAsyncSequence(TableQuery[UserTable] ++= students)

      val users = students.map(_.toUniqueEntity)
      async(syncWith(keycloak).fetchAndUpdateUsers(users))(_ shouldBe UserSyncService.Summary(updated = 18, failed = 2))

      keycloak.mostAtOnce.get should ((be > 1).and(be <= 4))
      runAsync(TableQuery[UserTable].filter(_.id.inSet(students.map(_.id))).result) { stored =>
        val (failed, updated) = stored.partition(u => Set("stu3", "stu4").contains(u.systemId))
        failed.map(_.lastname).toSet shouldBe Set("last")
        updated.map(u => (u.lastname, u.registrationId.value)).toSet shouldBe Set(("new last", "2"))
        updated.flatMap(_.enrollment).toSet shouldBe Set(degree.id)
      }
    }

    "only preview the changes of a single user" in {
      val employee = UserDb("emp", "cid", "last", "first", "mail", EmployeeStatus, None, None)
      val keycloak = new FakeKeycloak(id =>
        Future.successful(JsSuccess(KeycloakUser("first", "new last", "mail", id, "cid", None, None)))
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
