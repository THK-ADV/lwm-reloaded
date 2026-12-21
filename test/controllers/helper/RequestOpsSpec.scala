package controllers.helper

import auth.UserToken
import keycloakapi.KeycloakUser
import database.helper.UserStatus.EmployeeStatus
import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec
import play.api.test.FakeRequest

class RequestOpsSpec extends AnyWordSpec with TestBaseDefinition with RequestOps {

  "A RequestOpsSpec" should {
    "build query strings by using paths" in {
      val fake = FakeRequest("GET", "/fake?existing=yeah&more=yes")

      fake.queryString shouldBe Map(
        "existing" -> Seq("yeah"),
        "more"     -> Seq("yes")
      )
    }

    "append params to empty query string" in {
      val fake = FakeRequest("GET", "/fake")
        .appending("key" -> Seq("value"), "second" -> Seq("second_value"))
        .appending("yet_another" -> Seq("value2"))

      fake.queryString shouldBe Map(
        "key"         -> Seq("value"),
        "second"      -> Seq("second_value"),
        "yet_another" -> Seq("value2")
      )
    }

    "append params to existing query string" in {
      val fake = FakeRequest("GET", "/fake?existing=yeah")
        .appending("key" -> Seq("value"), "second" -> Seq("second_value"))
        .appending("yet_another" -> Seq("value2"))

      fake.queryString shouldBe Map(
        "existing"    -> Seq("yeah"),
        "key"         -> Seq("value"),
        "second"      -> Seq("second_value"),
        "yet_another" -> Seq("value2")
      )
    }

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
