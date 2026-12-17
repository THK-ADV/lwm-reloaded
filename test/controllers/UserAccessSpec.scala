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
import org.mockito.ArgumentMatchers.any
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
    AbstractDaoSpec.populateEmployees(2).map(e => e.copy(systemId = s"e${e.systemId}")): @unchecked
  private val List(anna, ben, carl) = AbstractDaoSpec
    .populateStudents(3)(degrees)
    .zip(List("anna", "ben", "carl"))
    .map { case (s, id) => s.copy(systemId = id, enrollment = Some(degrees.head.id)) }: @unchecked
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
    route(app, FakeRequest(method, path).withHeaders("X-User" -> user.systemId).withJsonBody(Json.obj())).get

  private def buddy(user: UUID, buddy: String) = s"/labworks/${labwork.id}/users/$user/buddies/$buddy"

  "A UserController" should {
    "tell students whether the chosen partner has chosen them too" in {
      val mutual = send(GET, buddy(anna.id, "ben"), anna)
      status(mutual) shouldBe OK
      (contentAsJson(mutual) \ "message").as[String] should include("ebenfalls referenziert")

      val oneSided = send(GET, buddy(anna.id, "carl"), anna)
      status(oneSided) shouldBe OK
      (contentAsJson(oneSided) \ "message").as[String] should include("muss Dich ebenfalls referenzieren")
    }

    "only tell students what they can choose from anyway" in {
      contentAsJson(send(GET, buddy(anna.id, "ben"), anna)) shouldBe Json.obj(
        "status"  -> "OK",
        "type"    -> "Allowed",
        "buddy"   -> Json.obj("id" -> ben.id, "systemId" -> "ben"),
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
      val latest = KeycloakUser("first", "renamed", "mail", employee.systemId, "cid", None, None)
      when(keycloak.fetchUser(any())(any())).thenReturn(Future.successful((employee.toUniqueEntity, JsSuccess(latest))))

      status(send(PUT, s"/usersSync/${employee.id}", employee)) shouldBe FORBIDDEN

      val result = send(PUT, s"/usersSync/${employee.id}", admin)
      status(result) shouldBe OK
      contentAsJson(result).as[JsObject].keys shouldBe Set("previous", "updated")
      (contentAsJson(result) \ "previous" \ "lastname").as[String] shouldBe employee.lastname
      (contentAsJson(result) \ "updated" \ "lastname").as[String] shouldBe "renamed"
    }
  }
}
