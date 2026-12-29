package controllers

import java.util.UUID

import base.AccessSpec
import dao.AbstractDaoSpec
import dao.LabworkApplicationDao
import database._
import play.api.libs.json.Json
import play.api.test.Helpers._
import security.LWMRole._

/** A student manages the own application and no other. */
final class LabworkApplicationControllerSpec extends AccessSpec {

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

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(
      TableQuery[DegreeTable].forceInsertAll(degrees),
      TableQuery[UserTable].forceInsertAll(List(lecturer, anna, ben, carl)),
      TableQuery[SemesterTable].forceInsert(semester),
      TableQuery[CourseTable].forceInsert(course),
      TableQuery[LabworkTable].forceInsert(labwork),
      TableQuery[RoleTable].forceInsertAll(AbstractDaoSpec.roles),
      TableQuery[AuthorityTable].forceInsertAll(
        AuthorityDb(lecturer.id, role(CourseManager), Some(course.id)) ::
          List(anna, ben, carl).map(u => AuthorityDb(u.id, role(StudentRole)))
      )
    )

  protected override def beforeEach(): Unit = {
    super.beforeEach()
    runAsyncSequence(
      applicationDao.lappFriendQuery.delete,
      applicationDao.tableQuery.delete,
      TableQuery[LabworkTable].map(l => (l.subscribable, l.published)).update((true, false))
    )
    async(applicationDao.submit(application, course = None))(_ => ())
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
        val created = send(ben, POST, path, body(ben.id))
        status(created) shouldBe BAD_REQUEST
        (contentAsJson(created) \ "message").as[String] should include("registration for this labwork is closed")
        status(send(anna, PUT, own, body(anna.id, ben.id))) shouldBe BAD_REQUEST
        status(send(anna, DELETE, own)) shouldBe BAD_REQUEST
        stored(_ shouldBe Vector(anna.id -> Set.empty))
      }
      status(send(lecturer, POST, managed, body(ben.id))) shouldBe CREATED
      status(send(lecturer, PUT, s"$managed/${application.id}", body(anna.id, ben.id))) shouldBe OK
      status(send(lecturer, DELETE, s"$managed/${application.id}")) shouldBe OK
      stored(_ shouldBe Vector(ben.id -> Set.empty))
    }

    "wait for registration changes before withdrawing" in {
      val closing   = TableQuery[LabworkTable].map(_.subscribable).update(false)
      val withdrawn = afterLock(closing)(send(anna, DELETE, s"/labworkApplications/${application.id}"))
      status(withdrawn) shouldBe BAD_REQUEST
      stored(_ shouldBe Vector(anna.id -> Set.empty))
    }

    "let students apply only for themselves" in {
      status(send(ben, POST, "/labworkApplications", body(carl.id))) shouldBe UNAUTHORIZED
      status(send(ben, POST, "/labworkApplications", body(ben.id))) shouldBe CREATED
      stored(_.map(_._1) should contain theSameElementsAs List(anna.id, ben.id))
    }

    "reject a partner without a CampusID even if the submitted UUID and degree are valid" in {
      val unlinked = ben.copy(id = UUID.randomUUID, campusId = UserDb.MissingCampusId)
      runAsyncSequence(TableQuery[UserTable].forceInsert(unlinked))
      try {
        status(send(ben, POST, "/labworkApplications", body(ben.id, unlinked.id))) shouldBe BAD_REQUEST
        status(
          send(anna, PUT, s"/labworkApplications/${application.id}", body(anna.id, unlinked.id))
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
        status(send(ben, POST, "/labworkApplications", body(ben.id))) shouldBe BAD_REQUEST
        status(send(carl, POST, "/labworkApplications", body(carl.id, ben.id))) shouldBe BAD_REQUEST
        status(send(anna, PUT, s"/labworkApplications/${application.id}", body(anna.id, ben.id))) shouldBe BAD_REQUEST
        status(
          send(anna, PUT, s"/labworkApplications/${application.id}", body(anna.id, lecturer.id))
        ) shouldBe BAD_REQUEST
        stored(_ shouldBe Vector(anna.id -> Set.empty))
      } finally runAsyncSequence(TableQuery[UserTable].filter(_.id === ben.id).map(_.enrollment).update(ben.enrollment))
    }

    "let students update only their own application" in {
      val path = s"/labworkApplications/${application.id}"
      status(send(ben, PUT, path, body(anna.id, carl.id))) shouldBe UNAUTHORIZED
      val denied = send(ben, PUT, path, body(ben.id, carl.id))
      status(denied) shouldBe BAD_REQUEST
      (contentAsString(denied) should not).include(anna.id.toString)
      (contentAsString(denied) should not).include("trace")
      stored(_ shouldBe Vector(anna.id -> Set.empty))

      status(send(anna, PUT, path, body(anna.id, anna.id, ben.id))) shouldBe BAD_REQUEST
      stored(_ shouldBe Vector(anna.id -> Set.empty))
      status(send(anna, PUT, path, body(anna.id, ben.id))) shouldBe OK
      stored(_ shouldBe Vector(anna.id -> Set(ben.id)))
    }

    "let students withdraw only their own application" in {
      val path = s"/labworkApplications/${application.id}"
      status(send(ben, DELETE, path)) shouldBe BAD_REQUEST
      stored(_.map(_._1) shouldBe Vector(anna.id))

      val deleted = send(anna, DELETE, path)
      status(deleted) shouldBe OK
      contentAsJson(deleted) shouldBe Json.obj("id" -> application.id)
      stored(_ shouldBe empty)
    }

    "not let students use the routes of course members" in {
      val path = s"/courses/${course.id}/labworkApplications"
      status(send(ben, POST, path, body(ben.id))) shouldBe FORBIDDEN
      status(send(anna, DELETE, s"$path/${application.id}")) shouldBe FORBIDDEN
    }
  }
}
