package controllers

import java.sql.Date
import java.sql.Time
import java.util.UUID

import scala.concurrent.Future

import auth.OAuthAuthorization
import base.HeaderAuthorization
import base.PostgresDbSpec
import dao.AbstractDaoSpec._
import database._
import models.SharedRules
import play.api.inject.bind
import play.api.inject.guice.GuiceableModule
import play.api.libs.json.JsNumber
import play.api.libs.json.JsObject
import play.api.libs.json.JsString
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import play.api.mvc.Result
import play.api.test.FakeRequest
import play.api.test.Helpers._
import security.LWMRole
import security.LWMRole._

/** Requests from a course may neither read nor change the report cards of another one. */
final class ReportCardAccessSpec extends PostgresDbSpec {

  import profile.api._

  private val mine    = labworks.head
  private val foreign = labworks.find(_.course != mine.course).get

  private val manager   = employees(1)
  private val admin     = employees(2)
  private val assistant = employees(3)
  private val owner     = students.head.copy(campusId = "cid-owner")
  private val stranger  = students(1).copy(campusId = "cid-stranger")

  private val myCard      = card(mine)
  private val foreignCard = card(foreign)
  private val myType      = ReportCardEntryTypeDb(myCard.id, "Testat")
  private val foreignType = ReportCardEntryTypeDb(foreignCard.id, "Testat")
  private val myRemark    = AnnotationDb(myCard.id, employees.head.id, "mine")
  private val remark      = AnnotationDb(foreignCard.id, manager.id, "foreign")

  private def card(labwork: LabworkDb) =
    ReportCardEntryDb(
      owner.id,
      labwork.id,
      "Aufgabe 1",
      Date.valueOf("2026-10-01"),
      Time.valueOf("08:00:00"),
      Time.valueOf("09:00:00"),
      rooms.head.id,
      Set.empty,
      0
    )

  // The group of a third labwork, which the stranger shares with another student.
  private val shared        = LabworkDb("shared", "", mine.semester, mine.course, mine.degree)
  private val mate          = students(2).copy(campusId = "cid-mate")
  private val group         = GroupDb("A", shared.id, Set.empty)
  private val strangersCard = card(shared).copy(student = stranger.id)
  private val element       = AssignmentEntryDb(shared.id, 0, "Aufgabe 1", Set.empty, 1)

  private def role(role: LWMRole) = roles.find(_.label == role.label).get.id

  private def send(user: UserDb, method: String, uri: String, body: Option[JsValue] = None): Future[Result] = {
    val request = FakeRequest(method, uri)
      .withHeaders("X-User" -> user.campusId, "X-First" -> user.firstname, "X-Status" -> user.status.label)
    body.fold(route(app, request).get)(json => route(app, request.withJsonBody(json)).get)
  }

  private val testat = Json.obj("entryType" -> "Testat", "bool" -> true, "int" -> 0)

  private def annotation(card: ReportCardEntryDb, author: UserDb = manager) =
    Json.obj("reportCardEntry" -> card.id, "author" -> author.id, "message" -> "Gut")

  private def reschedule(card: ReportCardEntryDb) =
    Json.obj(
      "reportCardEntry" -> card.id,
      "date"            -> "2026-10-08",
      "start"           -> "10:00:00",
      "end"             -> "11:00:00",
      "room"            -> rooms.head.id
    )

  private val rules = Json.arr(Json.obj("entryType" -> "Testat", "min" -> 1, "entries" -> List(0)))

  private def rulesFor(labworks: UUID*) = Json.obj("labworks" -> labworks, "rules" -> rules)

  /** The rules of a labwork as listed for the course. */
  private def listed(user: UserDb, course: UUID, labwork: LabworkDb): Option[JsObject] =
    contentAsJson(send(user, GET, s"/courses/$course/evaluationRules?semester=${labwork.semester}"))
      .as[List[JsObject]]
      .find(l => (l \ "id").as[UUID] == labwork.id)

  /** Everything which reads or changes the rules or results of a labwork, except for the lists themselves. */
  private def evaluationRequests(
      course: UUID,
      labwork: UUID,
      student: UUID
  ): List[(String, String, Option[JsValue])] = {
    val root = s"/courses/$course/labworks/$labwork"
    List(
      (PUT, s"/courses/$course/evaluationRules", Some(rulesFor(labwork))),
      (POST, s"/courses/$course/evaluationRules/preview", Some(rulesFor(labwork))),
      (POST, s"/courses/$course/reportCardEvaluations", Some(rulesFor(labwork))),
      (POST, s"/courses/$course/reportCardEvaluations?overwrite=true", Some(rulesFor(labwork))),
      (PUT, s"$root/reportCardEvaluations/$student", Some(Json.obj("passed" -> true))),
      (GET, s"$root/reportCardEvaluations/sheet", None),
      (GET, s"$root/reportCardEntries/csv", None),
      (DELETE, s"$root/reportCardEvaluations/$student", None)
    )
  }

  "The report card endpoints" should {

    "show students only their own report card" in {
      val own = send(owner, GET, s"/labworks/${mine.id}/reportCard")
      status(own) shouldBe OK
      (contentAsJson(own) \ 0 \ "entry" \ "id").as[UUID] shouldBe myCard.id
      contentAsJson(send(stranger, GET, s"/labworks/${mine.id}/reportCard")) shouldBe Json.arr()
      status(send(owner, GET, s"/courses/${mine.course}/labworks/${mine.id}/reportCardEntries/students")) shouldBe
        FORBIDDEN
    }

    "leave rules, evaluations, decisions and downloads to the course manager" in {
      val path  = s"/courses/${mine.course}/labworks/${mine.id}/reportCardEvaluations"
      val rules = (GET, s"/courses/${mine.course}/evaluationRules?semester=${mine.semester}", None)
      for {
        user                <- List(owner, assistant)
        (method, uri, body) <- rules :: evaluationRequests(mine.course, mine.id, mate.id)
      }
        withClue(s"${user.campusId} $method $uri")(status(send(user, method, uri, body)) shouldBe FORBIDDEN)
      status(send(owner, GET, path)) shouldBe FORBIDDEN
      status(send(assistant, GET, path)) shouldBe OK
      runAsync(TableQuery[ReportCardEvaluationTable].length.result)(_ shouldBe 0)

      try
        for ((method, uri, body) <- rules :: evaluationRequests(mine.course, mine.id, owner.id))
          withClue(s"$method $uri")(status(send(manager, method, uri, body)) shouldBe OK)
      finally runAsyncSequence(TableQuery[ReportCardEvaluationTable].delete)
    }

    "keep rules and results within the course" in {
      for ((method, uri, body) <- evaluationRequests(mine.course, foreign.id, owner.id))
        withClue(s"$method $uri")(
          status(send(manager, method, uri, body)) should (be(BAD_REQUEST).or(be(NOT_FOUND)))
        )
      contentAsJson(
        send(manager, GET, s"/courses/${mine.course}/labworks/${foreign.id}/reportCardEvaluations")
      ) shouldBe Json.arr()
      for ((method, path) <- List(PUT -> "evaluationRules", POST -> "reportCardEvaluations"))
        status(send(manager, method, s"/courses/${mine.course}/$path", Some(rulesFor(mine.id, foreign.id)))) shouldBe
          BAD_REQUEST
      runAsync(TableQuery[ReportCardEvaluationTable].length.result)(_ shouldBe 0)
      listed(manager, mine.course, foreign) shouldBe None
      listed(admin, foreign.course, foreign) shouldBe Some(
        Json.obj(
          "id"      -> foreign.id,
          "label"   -> foreign.label,
          "rules"   -> Json.arr(),
          "entries" -> Json.arr(Json.obj("index" -> 0, "label" -> foreignCard.label, "types" -> List("Testat")))
        )
      )
    }

    "prevent grading oneself individually, in a batch, by rules or by explicit evaluation" in {
      val root                = s"/courses/${mine.course}"
      val batchPath           = s"$root/labworks/${mine.id}/reportCardEntryTypes"
      val decision            = s"$root/labworks/${mine.id}/reportCardEvaluations"
      val task                = AssignmentEntryDb(mine.id, 0, myCard.label, Set.empty, 1)
      val team                = GroupDb("A", mine.id, Set.empty)
      val otherCard           = card(mine).copy(student = mate.id)
      val otherType           = ReportCardEntryTypeDb(otherCard.id, "Testat")
      val types               = TableQuery[ReportCardEntryTypeTable].filter(_.id.inSet(List(myType.id, otherType.id)))
      def batch(users: UUID*) =
        Some(
          Json.obj(
            "users"           -> users,
            "assignmentEntry" -> task.id,
            "entryType"       -> "Testat",
            "bool"            -> false
          )
        )
      def explicit(student: UUID) =
        Some(Json.obj("student" -> student, "labwork" -> mine.id, "group" -> team.id, "kind" -> "fastForward"))
      val grant = AuthorityDb(owner.id, role(CourseManager), Some(mine.course))
      runAsyncSequence(
        TableQuery[AuthorityTable].forceInsert(grant),
        TableQuery[GroupTable].forceInsert(team),
        TableQuery[GroupMembershipTable].forceInsertAll(List(owner, mate).map(u => GroupMembership(team.id, u.id))),
        TableQuery[AssignmentEntryTable].forceInsert(task),
        TableQuery[ReportCardEntryTable].forceInsert(otherCard),
        TableQuery[ReportCardEntryTypeTable].forceInsert(otherType)
      )
      try {
        status(send(owner, PUT, s"$root/reportCardEntryTypes/${myType.id}", Some(testat))) shouldBe NOT_FOUND
        status(send(owner, PUT, batchPath, batch(mate.id, owner.id))) shouldBe FORBIDDEN
        status(send(owner, PUT, s"$root/evaluateExplicit", explicit(owner.id))) shouldBe FORBIDDEN
        status(send(owner, PUT, s"$decision/${owner.id}", Some(Json.obj("passed" -> true)))) shouldBe FORBIDDEN
        status(send(owner, DELETE, s"$decision/${owner.id}")) shouldBe FORBIDDEN
        status(send(owner, PUT, s"$root/evaluationRules", Some(rulesFor(mine.id)))) shouldBe OK
        contentAsJson(
          send(owner, POST, s"$root/reportCardEvaluations?overwrite=true", Some(rulesFor(mine.id)))
        ) shouldBe Json.obj("passed" -> 0, "failed" -> 1)
        runAsync(types.result)(_ should contain theSameElementsAs List(myType, otherType))
        runAsync(TableQuery[ReportCardEvaluationTable].map(_.user).result)(_ shouldBe Seq(mate.id))

        val allowed = send(owner, PUT, batchPath, batch(mate.id))
        status(allowed) shouldBe CREATED
        contentAsJson(allowed).as[Int] shouldBe 1
        runAsync(types.result)(_ should contain theSameElementsAs List(myType, otherType.copy(bool = Some(false))))
        status(send(owner, PUT, s"$decision/${mate.id}", Some(Json.obj("passed" -> false)))) shouldBe OK
        status(send(owner, PUT, s"$root/evaluateExplicit", explicit(mate.id))) shouldBe OK
        runAsync(TableQuery[GroupMembershipTable].filter(_.group === team.id).map(_.user).result)(
          _ shouldBe Seq(owner.id)
        )
      } finally
        runAsyncSequence(
          TableQuery[AuthorityTable].filter(_.id === grant.id).delete,
          TableQuery[ReportCardEvaluationTable].delete
        )
    }

    "create and change only the author's annotations and preserve admin access" in {
      val path          = s"/courses/${mine.course}/annotations"
      val other         = s"$path/${myRemark.id}"
      val foreignAuthor = Some(annotation(myCard, employees.head))
      status(send(manager, POST, path, Some(annotation(myCard, admin)))) shouldBe FORBIDDEN
      status(send(manager, PUT, other, foreignAuthor)) shouldBe NOT_FOUND
      status(send(manager, DELETE, other)) shouldBe NOT_FOUND
      status(send(admin, PUT, other, Some(annotation(myCard, admin)))) shouldBe BAD_REQUEST
      status(send(admin, PUT, other, foreignAuthor)) shouldBe OK
      status(send(admin, DELETE, other)) shouldBe OK

      val ownBody = Some(annotation(strangersCard))
      val created = send(manager, POST, path, ownBody)
      status(created) shouldBe CREATED
      val own = s"$path/${(contentAsJson(created) \ "id").as[UUID]}"
      status(send(manager, PUT, own, ownBody)) shouldBe OK
      status(send(manager, DELETE, own)) shouldBe OK
    }

    "only change elements of the course" in {
      def requests(course: UUID, card: ReportCardEntryDb, entryType: ReportCardEntryTypeDb) =
        List(
          (PUT, s"/courses/$course/reportCardEntryTypes/${entryType.id}", testat),
          (POST, s"/courses/$course/annotations", annotation(card)),
          (POST, s"/courses/$course/reportCardReschedules", reschedule(card))
        )

      requests(mine.course, foreignCard, foreignType).foreach {
        case (method, uri, body) => status(send(manager, method, uri, Some(body))) shouldBe NOT_FOUND
      }
      requests(mine.course, myCard, myType).foreach {
        case (method, uri, body) => status(send(manager, method, uri, Some(body))) should (be(OK).or(be(CREATED)))
      }

      val annotations = s"/courses/${mine.course}/annotations/${remark.id}"
      status(send(manager, GET, s"/courses/${mine.course}/reportCardEntries/${foreignCard.id}/annotations")) shouldBe
        NOT_FOUND
      status(send(manager, PUT, annotations, Some(annotation(foreignCard)))) shouldBe NOT_FOUND
      status(send(manager, DELETE, annotations)) shouldBe NOT_FOUND

      runAsync(TableQuery[AnnotationTable].filter(_.reportCardEntry === foreignCard.id).result)(_ shouldBe Seq(remark))
      runAsync(TableQuery[ReportCardEntryTypeTable].filter(_.bool).map(_.id).result)(_ shouldBe Seq(myType.id))
    }
  }

  "Bad requests" should {

    "answer 400 to a known user" in {
      val course = s"/courses/${mine.course}"
      List(
        (PUT, s"$course/reportCardEntryTypes/${myType.id}"),
        (POST, s"$course/annotations"),
        (POST, s"$course/reportCardReschedules"),
        (PUT, s"$course/evaluationRules"),
        (POST, s"$course/evaluationRules/preview"),
        (POST, s"$course/reportCardEvaluations"),
        (PUT, s"$course/labworks/${mine.id}/reportCardEvaluations/${owner.id}")
      ).foreach { case (method, uri) => status(send(manager, method, uri, Some(Json.obj()))) shouldBe BAD_REQUEST }
      List(s"$course/evaluationRules", s"$course/labworks/${mine.id}/reportCardEvaluations/sheet").foreach(uri =>
        status(send(manager, GET, uri)) shouldBe BAD_REQUEST
      )
    }

    "reject rules nobody could mean" in {
      val valid   = rules.head.as[JsObject]
      val invalid = List(
        valid + ("entryType" -> JsString("Unbekannt")),
        valid + ("min"       -> JsNumber(0)),
        valid + ("entries"   -> Json.arr()),
        valid - "min",
        valid + ("attendanceEntries" -> Json.arr()),
        valid + ("attendanceEntries" -> Json.arr(1)) + ("entryType" -> JsString("Bonus"))
      )
      for (body <- rulesFor() :: invalid.map(rule => rulesFor(mine.id) + ("rules" -> Json.arr(rule))))
        withClue(body) {
          // The status alone could also mean that the rules do not suit the report cards.
          body.validate[SharedRules].isError shouldBe true
          status(send(manager, PUT, s"/courses/${mine.course}/evaluationRules", Some(body))) shouldBe BAD_REQUEST
        }
    }
  }

  "Schedule reset" should {
    "require course management and explicit confirmation before removing cards" in {
      val lab       = shared.copy(id = UUID.randomUUID, published = true)
      val path      = s"/courses/${mine.course}/labworks/${lab.id}/scheduleEntries"
      val confirmed = s"$path?includeReportCards=true"
      val cards     = TableQuery[ReportCardEntryTable]
      runAsyncSequence(TableQuery[LabworkTable] += lab, cards += card(lab))
      status(send(owner, DELETE, confirmed)) shouldBe FORBIDDEN
      status(send(manager, DELETE, path)) shouldBe BAD_REQUEST
      runAsync(cards.filter(_.labwork === lab.id).length.result)(_ shouldBe 1)
      status(send(manager, DELETE, confirmed)) shouldBe OK
      runAsync(cards.filter(_.labwork === lab.id).length.result)(_ shouldBe 0)
      runAsync(TableQuery[LabworkTable].filter(_.id === lab.id).map(_.published).result.head)(_ shouldBe false)
    }
  }

  "Changes that answer with a single value" should {

    "name it in a JSON object" in {
      val removal = Json.obj("labwork" -> shared.id, "student" -> stranger.id, "group" -> group.id)
      contentAsJson(send(manager, PUT, s"/courses/${mine.course}/removeFromGroup", Some(removal))) shouldBe
        Json.obj("reportCardEntries" -> 1)
      contentAsJson(send(manager, DELETE, s"/courses/${mine.course}/assignmentEntries/${element.id}")) shouldBe
        Json.obj("id" -> element.id)
      contentAsJson(
        send(manager, DELETE, s"/courses/${mine.course}/labworks/${shared.id}/scheduleEntries")
      ) shouldBe Json.obj("deleted" -> 0)
    }
  }

  protected override def bindings: Seq[GuiceableModule] =
    Seq(bind(classOf[OAuthAuthorization]).to(classOf[HeaderAuthorization]))

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(
      TableQuery[DegreeTable].forceInsertAll(degrees),
      TableQuery[UserTable].forceInsertAll(employees ++ List(owner, stranger, mate)),
      TableQuery[SemesterTable].forceInsertAll(semesters),
      TableQuery[RoomTable].forceInsertAll(rooms),
      TableQuery[CourseTable].forceInsertAll(courses),
      TableQuery[LabworkTable].forceInsertAll(shared :: labworks),
      TableQuery[RoleTable].forceInsertAll(roles),
      TableQuery[AuthorityTable].forceInsertAll(
        AuthorityDb(admin.id, role(Admin)) :: AuthorityDb(manager.id, role(CourseManager), Some(mine.course)) ::
          AuthorityDb(assistant.id, role(CourseEmployee), Some(mine.course)) ::
          List(owner, stranger).map(s => AuthorityDb(s.id, role(StudentRole)))
      ),
      TableQuery[ReportCardEntryTable].forceInsertAll(List(myCard, foreignCard, strangersCard)),
      TableQuery[ReportCardEntryTypeTable].forceInsertAll(List(myType, foreignType)),
      TableQuery[GroupTable].forceInsert(group),
      TableQuery[GroupMembershipTable].forceInsertAll(
        List(stranger, mate).map(student => GroupMembership(group.id, student.id))
      ),
      TableQuery[LabworkApplicationTable].forceInsert(LabworkApplicationDb(shared.id, stranger.id, Set.empty)),
      TableQuery[AssignmentEntryTable].forceInsert(element),
      TableQuery[AnnotationTable].forceInsertAll(List(myRemark, remark))
    )
}
