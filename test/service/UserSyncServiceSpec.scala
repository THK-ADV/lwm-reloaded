package service

import java.util.UUID

import base.AsyncSpec
import base.LwmFakeApplication
import base.TestBaseDefinition
import keycloakapi.KeycloakUser
import models.Employee
import models.Lecturer
import models.Student
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.inject.guice.GuiceableModule
import play.api.libs.json.JsError
import play.api.libs.json.JsSuccess

class UserSyncServiceSpec
    extends AnyWordSpec
    with TestBaseDefinition
    with GuiceOneAppPerSuite
    with LwmFakeApplication
    with AsyncSpec {

  val service = app.injector.instanceOf(classOf[UserSyncService])

  protected override def bindings: Seq[GuiceableModule] = Seq.empty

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
  }
}
