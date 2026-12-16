package controllers

import java.util.UUID

import scala.concurrent.Future

import auth.OAuthAuthorization
import auth.UserToken
import auth.VerifiedToken
import base.PostgresDbSpec
import dao.AbstractDaoSpec
import dao.AuthorityDao
import dao.LabworkApplicationDao
import database._
import play.api.inject.bind
import play.api.libs.json.JsObject
import play.api.libs.json.Json
import play.api.mvc.Request
import play.api.test.FakeRequest
import play.api.test.Helpers._

private class HeaderAuthorization extends OAuthAuthorization {
  def authorized[R](request: Request[R]): Future[VerifiedToken] = {
    val id = request.headers("User")
    Future.successful(UserToken("", "", "", id, id, "", "", None, None))
  }
}

/** A student manages the own application and no other. */
final class LabworkApplicationControllerSpec extends PostgresDbSpec {
  import scala.concurrent.ExecutionContext.Implicits.global

  import profile.api._

  private val applicationDao = app.injector.instanceOf(classOf[LabworkApplicationDao])

  private val degrees                = AbstractDaoSpec.populateDegrees(1)
  private val lecturer               = AbstractDaoSpec.populateEmployees(1).head.copy(systemId = "lecturer")
  private val List(anna, ben, carl)  = AbstractDaoSpec.populateStudents(3)(degrees): @unchecked
  private val semester               = AbstractDaoSpec.populateSemester(1).head
  private val course                 = CourseDb("", "", "", lecturer.id, 1)
  private val labwork                = LabworkDb("", "", semester.id, course.id, degrees.head.id)
  private val application            = LabworkApplicationDb(labwork.id, anna.id, Set.empty)

  protected override def bindings = Seq(bind(classOf[OAuthAuthorization]).to(classOf[HeaderAuthorization]))

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] = DBIO.seq(
    TableQuery[DegreeTable].forceInsertAll(degrees),
    TableQuery[UserTable].forceInsertAll(List(lecturer, anna, ben, carl)),
    TableQuery[SemesterTable].forceInsert(semester),
    TableQuery[CourseTable].forceInsert(course),
    TableQuery[LabworkTable].forceInsert(labwork),
    TableQuery[RoleTable].forceInsertAll(AbstractDaoSpec.roles)
  )

  protected override def beforeAll(): Unit = {
    super.beforeAll()
    val authorityDao = app.injector.instanceOf(classOf[AuthorityDao])
    val studentRole  = AbstractDaoSpec.roles.find(_.label == security.LWMRole.StudentRole.label).get
    async(authorityDao.createMany(List(anna, ben, carl).map(u => AuthorityDb(u.id, studentRole.id))))(_ => ())
  }

  protected override def beforeEach(): Unit = {
    super.beforeEach()
    runAsyncSequence(applicationDao.lappFriendQuery.delete, applicationDao.tableQuery.delete)
    async(applicationDao.submit(application, course = None))(_ => ())
  }

  private def send(method: String, path: String, user: UserDb, body: Option[JsObject] = None) = {
    val request = FakeRequest(method, path).withHeaders("User" -> user.systemId)
    route(app, body.fold(request.withJsonBody(Json.obj()))(request.withJsonBody(_))).get
  }

  private def body(applicant: UUID, friends: UUID*) =
    Some(Json.obj("labwork" -> labwork.id, "applicant" -> applicant, "friends" -> friends))

  private def stored(assert: Vector[(UUID, Set[UUID])] => Unit): Unit =
    async(applicationDao.preferences(labwork.id))(assert)

  "A LabworkApplicationController" should {
    "let students apply only for themselves" in {
      status(send(POST, "/labworkApplications", ben, body(carl.id))) shouldBe UNAUTHORIZED
      status(send(POST, "/labworkApplications", ben, body(ben.id))) shouldBe CREATED
      stored(_.map(_._1) should contain theSameElementsAs List(anna.id, ben.id))
    }

    "let students update only their own application" in {
      val path = s"/labworkApplications/${application.id}"
      status(send(PUT, path, ben, body(anna.id, carl.id))) shouldBe UNAUTHORIZED
      status(send(PUT, path, ben, body(ben.id, carl.id))) shouldBe BAD_REQUEST
      stored(_ shouldBe Vector(anna.id -> Set.empty))

      status(send(PUT, path, anna, body(anna.id, ben.id))) shouldBe OK
      stored(_ shouldBe Vector(anna.id -> Set(ben.id)))
    }

    "let students withdraw only their own application" in {
      val path = s"/labworkApplications/${application.id}"
      status(send(DELETE, path, ben)) shouldBe BAD_REQUEST
      stored(_.map(_._1) shouldBe Vector(anna.id))

      val deleted = send(DELETE, path, anna)
      status(deleted) shouldBe OK
      contentAsJson(deleted) shouldBe Json.obj("id" -> application.id)
      stored(_ shouldBe empty)
    }

    "not let students use the routes of course members" in {
      val path = s"/courses/${course.id}/labworkApplications"
      status(send(POST, path, ben, body(ben.id))) shouldBe FORBIDDEN
      status(send(DELETE, s"$path/${application.id}", anna)) shouldBe FORBIDDEN
    }
  }
}
