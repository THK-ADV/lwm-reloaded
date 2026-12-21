package controllers

import java.util.UUID

import auth.OAuthAuthorization
import base.HeaderAuthorization
import base.PostgresDbSpec
import dao.AbstractDaoSpec
import dao.AuthorityDao
import dao.LabworkApplicationDao
import database._
import play.api.inject.bind
import play.api.libs.json.JsObject
import play.api.libs.json.Json
import play.api.test.FakeRequest
import play.api.test.Helpers._

/** A student manages the own application and no other. */
final class LabworkApplicationControllerSpec extends PostgresDbSpec {

  import profile.api._

  private val applicationDao = app.injector.instanceOf(classOf[LabworkApplicationDao])

  private val degrees  = AbstractDaoSpec.populateDegrees(1)
  private val lecturer =
    AbstractDaoSpec.populateEmployees(1).head.copy(campusId = "cid-lecturer")
  private val List(anna, ben, carl) = AbstractDaoSpec.populateStudents(3)(degrees): @unchecked
  private val semester              = AbstractDaoSpec.populateSemester(1).head
  private val course                = CourseDb("", "", "", lecturer.id, 1)
  private val labwork               = LabworkDb("", "", semester.id, course.id, degrees.head.id, subscribable = true)
  private val application           = LabworkApplicationDb(labwork.id, anna.id, Set.empty)

  protected override def bindings = Seq(bind(classOf[OAuthAuthorization]).to(classOf[HeaderAuthorization]))

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(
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
    val managerRole  = AbstractDaoSpec.roles.find(_.label == security.LWMRole.CourseManager.label).get
    async(authorityDao.create(AuthorityDb(lecturer.id, managerRole.id, Some(course.id))))(_ => ())
    async(authorityDao.createMany(List(anna, ben, carl).map(u => AuthorityDb(u.id, studentRole.id))))(_ => ())
  }

  protected override def beforeEach(): Unit = {
    super.beforeEach()
    runAsyncSequence(
      applicationDao.lappFriendQuery.delete,
      applicationDao.tableQuery.delete,
      TableQuery[LabworkTable].map(l => (l.subscribable, l.published)).update((true, false))
    )
    async(applicationDao.submit(application, course = None))(_ => ())
  }

  private def send(method: String, path: String, user: UserDb, body: Option[JsObject] = None) = {
    val request = FakeRequest(method, path).withHeaders("X-User" -> user.campusId, "X-Status" -> user.status.label)
    route(app, body.fold(request.withJsonBody(Json.obj()))(request.withJsonBody(_))).get
  }

  private def body(applicant: UUID, friends: UUID*) =
    Some(Json.obj("labwork" -> labwork.id, "applicant" -> applicant, "friends" -> friends))

  private def stored(assert: Vector[(UUID, Set[UUID])] => Unit): Unit =
    async(applicationDao.preferences(labwork.id))(assert)

  "A LabworkApplicationController" should {
    "allow only managers to change applications when registration is closed or the labwork published" in {
      val path    = "/labworkApplications"
      val own     = s"$path/${application.id}"
      val managed = s"/courses/${course.id}$path"
      for (flags <- List((true, true), (false, false))) {
        runAsyncSequence(TableQuery[LabworkTable].map(l => (l.subscribable, l.published)).update(flags))
        val created = send(POST, path, ben, body(ben.id))
        status(created) shouldBe BAD_REQUEST
        (contentAsJson(created) \ "message").as[String] should include("registration for this labwork is closed")
        status(send(PUT, own, anna, body(anna.id, ben.id))) shouldBe BAD_REQUEST
        status(send(DELETE, own, anna)) shouldBe BAD_REQUEST
        stored(_ shouldBe Vector(anna.id -> Set.empty))
      }
      status(send(POST, managed, lecturer, body(ben.id))) shouldBe CREATED
      status(send(PUT, s"$managed/${application.id}", lecturer, body(anna.id, ben.id))) shouldBe OK
      status(send(DELETE, s"$managed/${application.id}", lecturer)) shouldBe OK
      stored(_ shouldBe Vector(ben.id -> Set.empty))
    }

    "wait for registration changes before withdrawing" in {
      val closing   = TableQuery[LabworkTable].map(_.subscribable).update(false)
      val withdrawn = afterLock(closing)(send(DELETE, s"/labworkApplications/${application.id}", anna))
      status(withdrawn) shouldBe BAD_REQUEST
      stored(_ shouldBe Vector(anna.id -> Set.empty))
    }

    "let students apply only for themselves" in {
      status(send(POST, "/labworkApplications", ben, body(carl.id))) shouldBe UNAUTHORIZED
      status(send(POST, "/labworkApplications", ben, body(ben.id))) shouldBe CREATED
      stored(_.map(_._1) should contain theSameElementsAs List(anna.id, ben.id))
    }

    "reject a partner without a CampusID even if the submitted UUID and degree are valid" in {
      val unlinked = ben.copy(id = UUID.randomUUID, campusId = UserDb.MissingCampusId)
      runAsyncSequence(TableQuery[UserTable].forceInsert(unlinked))
      try {
        status(send(POST, "/labworkApplications", ben, body(ben.id, unlinked.id))) shouldBe BAD_REQUEST
        status(
          send(PUT, s"/labworkApplications/${application.id}", anna, body(anna.id, unlinked.id))
        ) shouldBe BAD_REQUEST
        stored(_ shouldBe Vector(anna.id -> Set.empty))
      } finally runAsyncSequence(TableQuery[UserTable].filter(_.id === unlinked.id).delete)
    }

    "check the degree of applicants and partners on submission and revision" in {
      val other = DegreeDb("other", "other")
      runAsyncSequence(
        TableQuery[DegreeTable].forceInsert(other),
        TableQuery[UserTable].filter(_.id === ben.id).map(_.enrollment).update(Some(other.id))
      )
      try {
        status(send(POST, "/labworkApplications", ben, body(ben.id))) shouldBe BAD_REQUEST
        status(send(POST, "/labworkApplications", carl, body(carl.id, ben.id))) shouldBe BAD_REQUEST
        status(send(PUT, s"/labworkApplications/${application.id}", anna, body(anna.id, ben.id))) shouldBe BAD_REQUEST
        status(
          send(PUT, s"/labworkApplications/${application.id}", anna, body(anna.id, lecturer.id))
        ) shouldBe BAD_REQUEST
        stored(_ shouldBe Vector(anna.id -> Set.empty))
      } finally runAsyncSequence(TableQuery[UserTable].filter(_.id === ben.id).map(_.enrollment).update(ben.enrollment))
    }

    "let students update only their own application" in {
      val path = s"/labworkApplications/${application.id}"
      status(send(PUT, path, ben, body(anna.id, carl.id))) shouldBe UNAUTHORIZED
      val denied = send(PUT, path, ben, body(ben.id, carl.id))
      status(denied) shouldBe BAD_REQUEST
      (contentAsString(denied) should not).include(anna.id.toString)
      (contentAsString(denied) should not).include("trace")
      stored(_ shouldBe Vector(anna.id -> Set.empty))

      status(send(PUT, path, anna, body(anna.id, anna.id, ben.id))) shouldBe BAD_REQUEST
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
