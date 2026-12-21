package controllers

import java.util.UUID

import scala.concurrent.Future

import auth.OAuthAuthorization
import base.HeaderAuthorization
import base.PostgresDbSpec
import dao.AbstractDaoSpec
import database._
import keycloakapi.KeycloakApiService
import keycloakapi.KeycloakUser
import org.mockito.Mockito.when
import org.scalatestplus.mockito.MockitoSugar
import play.api.inject.bind
import play.api.libs.json.JsNull
import play.api.libs.json.JsObject
import play.api.libs.json.JsSuccess
import play.api.libs.json.Json
import play.api.test.FakeRequest
import play.api.test.Helpers._
import security.LWMRole._

/** Sends requests through routing, authorization and the database to check who gets to see or change which user. */
final class UserAccessSpec extends PostgresDbSpec with MockitoSugar {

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

  protected override def bindings =
    Seq(
      bind(classOf[OAuthAuthorization]).to(classOf[HeaderAuthorization]),
      bind(classOf[KeycloakApiService]).toInstance(keycloak)
    )

  private def authority(user: UserDb, role: security.LWMRole) =
    AuthorityDb(user.id, AbstractDaoSpec.roles.find(_.label == role.label).get.id)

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

  private def send(method: String, path: String, user: UserDb) =
    route(
      app,
      FakeRequest(method, path)
        .withHeaders("X-User" -> user.campusId, "X-Status" -> user.status.label)
        .withJsonBody(Json.obj())
    ).get

  private def buddy(user: UUID, buddy: String) = s"/labworks/${labwork.id}/users/$user/buddies/$buddy"

  "A UserController" should {
    "register a CampusID once, then update the same account from the token only" in {
      def sendAs(method: String, uri: String, first: String) =
        route(
          app,
          FakeRequest(method, uri)
            .withHeaders("X-User" -> "fresh-cid", "X-Status" -> "student", "X-First" -> first)
            .withJsonBody(Json.obj("campusId" -> admin.campusId, "status" -> "employee"))
        ).get

      status(sendAs(GET, "/authorities", "First")) shouldBe CONFLICT
      val created = sendAs(POST, "/users", "First")
      status(created) shouldBe CREATED
      val user = contentAsJson(created)
      (user \ "campusId").as[String] shouldBe "fresh-cid"
      (user \ "systemId").toOption shouldBe None
      (user \ "registrationId").as[String] shouldBe "001"
      val updated = sendAs(POST, "/users", "Changed")
      status(updated) shouldBe CREATED
      (contentAsJson(updated) \ "id").get shouldBe (user \ "id").get
      val grants = contentAsJson(sendAs(GET, "/authorities", "Changed")).as[List[JsObject]]
      (contentAsJson(updated) \ "authorities").as[List[JsObject]] shouldBe grants
      (user \ "authorities").as[List[JsObject]] should have size 1
      grants should have size 1
      (grants.head \ "user" \ "firstname").as[String] shouldBe "Changed"
      (grants.head \ "user" \ "campusId").as[String] shouldBe "fresh-cid"
      (grants.head \ "user" \ "systemId").toOption shouldBe None
      (grants.head \ "role" \ "label").as[String] shouldBe StudentRole.label
    }

    "not expose the obsolete profile PUT" in {
      val request = FakeRequest(PUT, s"/users/${employee.id}")
        .withHeaders("X-User" -> admin.campusId)
        .withJsonBody(Json.obj("campusId" -> employee.campusId))
      status(route(app, request).get) shouldBe NOT_FOUND
    }

    "require an active global basic or admin grant even at login" in {
      val member = employee.copy(id = UUID.randomUUID, campusId = "only-course")
      runAsyncSequence(
        TableQuery[UserTable].forceInsert(member),
        TableQuery[AuthorityTable].forceInsert(authority(member, CourseManager).copy(course = Some(course.id)))
      )
      status(send(POST, "/users", member)) shouldBe FORBIDDEN
      status(send(GET, "/authorities", member)) shouldBe FORBIDDEN
      status(send(POST, "/users", admin)) shouldBe CREATED
    }

    "reject an ambiguous CampusID on both authorization and direct registration" in withLegacyCampusIds {
      val clone = employee.copy(id = UUID.randomUUID, campusId = admin.campusId.toUpperCase)
      runAsyncSequence(TableQuery[UserTable].forceInsert(clone))
      try {
        status(send(GET, "/authorities", admin)) shouldBe FORBIDDEN
        status(send(POST, "/users", admin)) shouldBe FORBIDDEN
      } finally runAsyncSequence(TableQuery[UserTable].filter(_.id === clone.id).delete)
    }

    "tell students whether the chosen partner has chosen them too" in {
      val mutual = send(GET, buddy(anna.id, "BeN"), anna)
      status(mutual) shouldBe OK
      (contentAsJson(mutual) \ "message").as[String] should include("ebenfalls referenziert")

      val oneSided = send(GET, buddy(anna.id, "carl"), anna)
      status(oneSided) shouldBe OK
      (contentAsJson(oneSided) \ "message").as[String] should include("muss Dich ebenfalls referenzieren")
    }

    "never match a partner by a legacy identifier or offer an unlinked account" in {
      val old = ben.copy(campusId = UserDb.MissingCampusId, id = UUID.randomUUID)
      runAsyncSequence(
        TableQuery[UserTable].forceInsert(old),
        sqlu"""update "USERS" set "SYSTEM_ID" = 'oldlogin' where "CAMPUS_ID" = 'ben'"""
      )
      try {
        val options = contentAsJson(send(GET, s"/users/buddies/${degrees.head.id}", anna)).as[List[JsObject]]
        options should contain(Json.obj("id" -> ben.id, "campusId" -> "ben"))
        options.map(o => (o \ "id").as[UUID]) should not contain old.id
        val unknown = contentAsJson(send(GET, buddy(anna.id, "oldlogin"), anna))
        (unknown \ "type").as[String] shouldBe "NotExisting"
        (unknown \ "buddy").get shouldBe JsNull
      } finally runAsyncSequence(TableQuery[UserTable].filter(_.id === old.id).delete)
    }

    "only tell students what they can choose from anyway" in {
      contentAsJson(send(GET, buddy(anna.id, "ben"), anna)) shouldBe Json.obj(
        "status"  -> "OK",
        "type"    -> "Allowed",
        "buddy"   -> Json.obj("id" -> ben.id, "campusId" -> "ben"),
        "message" -> "Dein Partner ben hat Dich ebenfalls referenziert."
      )
      contentAsJson(send(GET, buddy(anna.id, "unknown"), anna)) shouldBe Json.obj(
        "status"  -> "KO",
        "type"    -> "NotExisting",
        "buddy"   -> JsNull,
        "message" -> "Dein Partner unknown existiert nicht oder hat sich noch nicht im Praktikumstool angemeldet."
      )
    }

    "not tell students about the partners of others" in {
      status(send(GET, buddy(ben.id, "anna"), carl)) shouldBe FORBIDDEN
      status(send(GET, buddy(ben.id, "anna"), employee)) shouldBe FORBIDDEN
      status(send(GET, buddy(ben.id, "anna"), admin)) shouldBe OK
    }
  }

  "A UserSyncController" should {
    "show what has changed" in {
      val latest = KeycloakUser("first", "renamed", "mail", employee.campusId, employee.status, Nil, None)
      when(keycloak.fetchUser(employee.campusId)).thenReturn(Future.successful(JsSuccess(latest)))

      status(send(PUT, s"/usersSync/${employee.id}", employee)) shouldBe FORBIDDEN

      val result = send(PUT, s"/usersSync/${employee.id}", admin)
      status(result) shouldBe OK
      contentAsJson(result).as[JsObject].keys shouldBe Set("previous", "updated")
      (contentAsJson(result) \ "previous" \ "lastname").as[String] shouldBe employee.lastname
      (contentAsJson(result) \ "updated" \ "lastname").as[String] shouldBe "renamed"
    }
  }
}
