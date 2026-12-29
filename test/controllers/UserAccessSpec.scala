package controllers

import java.util.UUID

import scala.concurrent.Future

import base.AccessSpec
import dao.AbstractDaoSpec
import database._
import keycloakapi.KeycloakApiService
import keycloakapi.KeycloakUser
import org.mockito.Mockito.when
import org.scalatestplus.mockito.MockitoSugar
import play.api.inject.bind
import play.api.libs.json.JsObject
import play.api.libs.json.Json
import play.api.test.Helpers._
import security.LWMRole._

final class UserAccessSpec extends AccessSpec with MockitoSugar {

  import profile.api._

  private val degrees               = AbstractDaoSpec.populateDegrees(2)
  private val List(admin, employee) =
    AbstractDaoSpec
      .populateEmployees(2)
      .map(e => e.copy(campusId = s"e${e.campusId}")): @unchecked
  private val List(anna, ben, carl) = AbstractDaoSpec
    .populateStudents(3)(degrees)
    .zip(List("anna", "ben", "carl"))
    .map { case (s, id) => s.copy(campusId = id, enrollment = Some(degrees.head.id)) }: @unchecked
  private val semester    = AbstractDaoSpec.populateSemester(1).head
  private val course      = CourseDb("", "", "", employee.id, 1)
  private val labwork     = LabworkDb("", "", semester.id, course.id, degrees.head.id)
  private val application = LabworkApplicationDb(labwork.id, ben.id, Set(anna.id))

  private lazy val keycloak = mock[KeycloakApiService]

  protected override def bindings = super.bindings :+ bind(classOf[KeycloakApiService]).toInstance(keycloak)

  private def authority(user: UserDb, role: security.LWMRole) = AuthorityDb(user.id, this.role(role))

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(
      TableQuery[DegreeTable].forceInsertAll(degrees),
      TableQuery[UserTable].forceInsertAll(List(admin, employee, anna, ben, carl)),
      TableQuery[RoleTable].forceInsertAll(AbstractDaoSpec.roles),
      TableQuery[AuthorityTable].forceInsertAll(
        authority(admin, Admin) :: authority(employee, EmployeeRole) ::
          List(anna, ben, carl).map(authority(_, StudentRole))
      ),
      TableQuery[SemesterTable].forceInsert(semester),
      TableQuery[CourseTable].forceInsert(course),
      TableQuery[LabworkTable].forceInsert(labwork),
      TableQuery[LabworkApplicationTable].forceInsert(application),
      TableQuery[LabworkApplicationFriendTable].forceInsert(LabworkApplicationFriend(application.id, anna.id))
    )

  private def buddy(user: UUID, buddy: String) = s"/labworks/${labwork.id}/users/$user/buddies/$buddy"

  "A UserController" should {
    "register a CampusID once, then update the same account from the token only" in {
      val fresh   = anna.copy(campusId = "fresh-cid", firstname = "First")
      val changed = fresh.copy(firstname = "Changed")
      val forged  = Some(Json.obj("campusId" -> admin.campusId, "status" -> "employee"))

      status(send(fresh, GET, "/authorities")) shouldBe CONFLICT
      val created = send(fresh, POST, "/users", forged)
      status(created) shouldBe CREATED
      val user = contentAsJson(created)
      (user \ "campusId").as[String] shouldBe "fresh-cid"
      (user \ "systemId").toOption shouldBe None
      (user \ "registrationId").as[String] shouldBe "001"
      val updated = send(changed, POST, "/users", forged)
      status(updated) shouldBe CREATED
      (contentAsJson(updated) \ "id").get shouldBe (user \ "id").get
      val grants = contentAsJson(send(changed, GET, "/authorities")).as[List[JsObject]]
      (contentAsJson(updated) \ "authorities").as[List[JsObject]] shouldBe grants
      (user \ "authorities").as[List[JsObject]] should have size 1
      grants should have size 1
      (grants.head \ "user" \ "firstname").as[String] shouldBe "Changed"
      (grants.head \ "user" \ "campusId").as[String] shouldBe "fresh-cid"
      (grants.head \ "user" \ "systemId").toOption shouldBe None
      (grants.head \ "role" \ "label").as[String] shouldBe StudentRole.label
    }

    "require an active global basic or admin grant even at login" in {
      val member = employee.copy(id = UUID.randomUUID, campusId = "only-course")
      runAsyncSequence(
        TableQuery[UserTable].forceInsert(member),
        TableQuery[AuthorityTable].forceInsert(authority(member, CourseManager).copy(course = Some(course.id)))
      )
      status(send(member, POST, "/users")) shouldBe FORBIDDEN
      status(send(member, GET, "/authorities")) shouldBe FORBIDDEN
      status(send(admin, POST, "/users")) shouldBe CREATED
    }

    "reject an ambiguous CampusID on both authorization and direct registration" in withLegacyCampusIds {
      val clone = employee.copy(id = UUID.randomUUID, campusId = admin.campusId.toUpperCase)
      runAsyncSequence(TableQuery[UserTable].forceInsert(clone))
      try {
        status(send(admin, GET, "/authorities")) shouldBe FORBIDDEN
        status(send(admin, POST, "/users")) shouldBe FORBIDDEN
      } finally runAsyncSequence(TableQuery[UserTable].filter(_.id === clone.id).delete)
    }

    "never match a partner by a legacy identifier or offer an unlinked account" in {
      val old = ben.copy(campusId = UserDb.MissingCampusId, id = UUID.randomUUID)
      runAsyncSequence(
        TableQuery[UserTable].forceInsert(old),
        sqlu"""update "USERS" set "SYSTEM_ID" = 'oldlogin' where "CAMPUS_ID" = 'ben'"""
      )
      try {
        val options = contentAsJson(send(anna, GET, s"/users/buddies/${degrees.head.id}")).as[List[JsObject]]
        options should contain(Json.obj("id" -> ben.id, "campusId" -> "ben"))
        options.map(o => (o \ "id").as[UUID]) should not contain old.id
        val unknown = contentAsJson(send(anna, GET, buddy(anna.id, "oldlogin")))
        (unknown \ "message").as[String] should include("existiert nicht")
      } finally runAsyncSequence(TableQuery[UserTable].filter(_.id === old.id).delete)
    }

    "tell students whether the chosen partner has chosen them too, and only what they can choose from anyway" in {
      for (
        (partner, hint) <- List(
          "BeN"     -> "ben hat Dich ebenfalls referenziert.",
          "carl"    -> "carl muss Dich ebenfalls referenzieren, ansonsten wird dieser Partnerwunsch nicht berücksichtigt.",
          "unknown" -> "unknown existiert nicht oder hat sich noch nicht im Praktikumstool angemeldet."
        )
      )
        contentAsJson(send(anna, GET, buddy(anna.id, partner))) shouldBe Json.obj("message" -> s"Dein Partner $hint")
    }

    "not tell students about the partners of others" in {
      status(send(carl, GET, buddy(ben.id, "anna"))) shouldBe FORBIDDEN
      status(send(employee, GET, buddy(ben.id, "anna"))) shouldBe FORBIDDEN
      status(send(admin, GET, buddy(ben.id, "anna"))) shouldBe OK
    }
  }

  "A UserSyncController" should {
    "show what has changed" in {
      val latest = KeycloakUser("first", "renamed", "mail", employee.campusId, employee.status, Nil, None)
      when(keycloak.fetchUser(employee.campusId)).thenReturn(Future.successful(latest))

      status(send(employee, PUT, s"/usersSync/${employee.id}")) shouldBe FORBIDDEN
      status(send(admin, PUT, s"/usersSync/${employee.id}?preview=true")) shouldBe BAD_REQUEST

      val result = send(admin, PUT, s"/usersSync/${employee.id}")
      status(result) shouldBe OK
      contentAsJson(result).as[JsObject].keys shouldBe Set("previous", "updated")
      (contentAsJson(result) \ "previous" \ "lastname").as[String] shouldBe employee.lastname
      (contentAsJson(result) \ "updated" \ "lastname").as[String] shouldBe "renamed"
    }
  }
}
