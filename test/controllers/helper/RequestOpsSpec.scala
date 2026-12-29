package controllers.helper

import auth.UserToken
import keycloakapi.KeycloakUser
import database.helper.UserStatus.EmployeeStatus
import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec
import play.api.test.FakeRequest

class RequestOpsSpec extends AnyWordSpec with TestBaseDefinition with RequestOps {

  "A RequestOpsSpec" should {
    "extract user token if present" in {
      val fake    = FakeRequest("GET", "/")
      val token   = UserToken("id", KeycloakUser("first", "last", "email", "campusId value", EmployeeStatus, Nil, None))
      val updated = fake.addAttr(RequestOps.UserToken, token)

      updated.userToken.value shouldBe token
      updated.campusId.value shouldBe "campusId value"
    }

    "not extract user token if absent" in {
      val fake = FakeRequest("GET", "/")

      fake.userToken shouldBe None
      fake.campusId shouldBe None
    }
  }
}
