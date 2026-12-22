package dao

import java.sql.Date
import java.sql.Time
import java.sql.Timestamp
import java.util.UUID

import base.PostgresDbSpec
import database._
import models.EvaluationRule
import models.Graduate
import models.GraduatesLabwork
import models.RawJson
import models.ReportCardEntryType._
import play.api.libs.json.JsObject
import play.api.libs.json.JsValue
import play.api.libs.json.Json

final class ReportCardEvaluationDaoSpec extends PostgresDbSpec {

  import AbstractDaoSpec._
  import profile.api._

  private val dao         = app.injector.instanceOf(classOf[ReportCardEvaluationDao])
  private val evaluations = TableQuery[ReportCardEvaluationTable]
  private val cards       = TableQuery[ReportCardEntryTable]
  private val types       = TableQuery[ReportCardEntryTypeTable]

  private val labwork     = labworks.head
  private val sibling     = labwork.copy(label = "sibling", id = UUID.randomUUID)
  private val otherCourse = courses.find(_.id != labwork.course).get.id
  private val foreign     = labworks.find(_.course == otherCourse).fold(UUID.randomUUID)(_.id)
  private val student     = students.head
  private val long        = Timestamp.valueOf("2020-01-01 12:30:00")

  private val att   = Attendance.entryType
  private val cert  = Certificate.entryType
  private val bonus = Bonus.entryType

  private val noRules = "Für dieses Praktikum sind keine Bestehensregeln festgelegt."

  protected override def beforeEach(): Unit = {
    super.beforeEach()
    runAsyncSequence(
      evaluations.delete,
      types.delete,
      cards.delete,
      sqlu"""update "LABWORK" set "EVALUATION_RULES" = '[]'"""
    )
  }

  private type Mark = (String, Option[Boolean], Int)

  private def passed(entryType: String): Mark             = (entryType, Some(true), 0)
  private def failed(entryType: String): Mark             = (entryType, Some(false), 0)
  private def open(entryType: String): Mark               = (entryType, None, 0)
  private def points(entryType: String, value: Int): Mark = (entryType, None, value)

  private def reportCard(student: UserDb, labwork: LabworkDb = labwork)(entries: Set[Mark]*) = {
    val rows = entries.zipWithIndex.map {
      case (marks, index) =>
        ReportCardEntryDb(
          student.id,
          labwork.id,
          s"$index",
          Date.valueOf("2026-10-01"),
          Time.valueOf("08:00:00"),
          Time.valueOf("09:00:00"),
          rooms.head.id,
          Set.empty,
          index
        ) -> marks
    }
    runAsyncSequence(
      cards.forceInsertAll(rows.map(_._1)),
      types.forceInsertAll(rows.flatMap {
        case (card, marks) =>
          marks.map { case (entryType, bool, int) => ReportCardEntryTypeDb(card.id, entryType, bool, int) }
      })
    )
  }

  private def rule(entryType: String, min: Int, entries: Int*) =
    EvaluationRule(entryType, min, Option.when(entries.nonEmpty)(entries.toList))

  private def store(rules: EvaluationRule*) =
    dao.updateRules(labwork.course, Set(labwork.id), rules.toList).futureValue shouldBe 1

  /** The labworks of the semester by id. */
  private def overview(course: UUID = labwork.course): Map[UUID, JsObject] =
    Json
      .parse(dao.rules(course, labwork.semester).futureValue.value)
      .as[List[JsObject]]
      .map(l => (l \ "id").as[UUID] -> l)
      .toMap

  private def rulesOf(labwork: LabworkDb): List[EvaluationRule] =
    (overview()(labwork.id) \ "rules").as[List[EvaluationRule]]

  /** Evaluates by the stored rules. */
  private def evaluate(overwrite: Boolean = false, evaluator: UserDb = employees.head): JsValue =
    Json.parse(
      dao.evaluate(labwork.course, Set(labwork.id), rulesOf(labwork), overwrite, evaluator.id).futureValue.value
    )

  private def previews(labworks: LabworkDb*)(rules: EvaluationRule*): Map[UUID, JsObject] =
    Json
      .parse(dao.preview(labwork.course, labworks.map(_.id).toSet, rules.toList, employees.head.id).futureValue.value)
      .as[List[JsObject]]
      .map(p => (p \ "labwork").as[UUID] -> (p - "labwork"))
      .toMap

  private def preview(rules: EvaluationRule*): JsValue = previews(labwork)(rules*)(labwork.id)

  /** Whether each of the rules on its own lets the student pass. */
  private def met(rules: EvaluationRule*): List[Boolean] =
    (preview(rules*) \ "met").as[List[Int]].map(_ == 1)

  private def result(student: UserDb, passed: Boolean, explicit: Boolean = false) =
    ReportCardEvaluationDb(student.id, labwork.id, passed, explicit, long)

  private def insertResults(all: ReportCardEvaluationDb*) = runAsyncSequence(evaluations.forceInsertAll(all))

  private def stored: Seq[ReportCardEvaluationDb] = db.run(evaluations.result).futureValue

  private def person(student: UserDb) =
    Json.obj(
      "id"        -> student.id,
      "campusId"  -> student.campusId,
      "lastname"  -> student.lastname,
      "firstname" -> student.firstname
    )

  private def results(json: RawJson): Map[String, (Option[Boolean], Boolean)] =
    Json
      .parse(json.value)
      .as[List[JsObject]]
      .map(r =>
        (r \ "student" \ "campusId").as[String] -> ((r \ "passed").asOpt[Boolean], (r \ "explicit").as[Boolean])
      )
      .toMap

  private def current = results(dao.results(labwork.course, labwork.id).futureValue)

  "A rule" should {

    "count passed entries, but sum up the points of the bonus" in {
      reportCard(student)(
        Set(passed(att), passed(cert)),
        Set(passed(att), failed(cert)),
        Set(passed(att), open(cert), points(bonus, 10)),
        Set(open(att), points(bonus, 5)),
        Set((cert, Some(true), 100))
      )

      met(rule(att, 3), rule(att, 4), rule(cert, 2), rule(cert, 3), rule(bonus, 15), rule(bonus, 16)) shouldBe
        List(true, false, true, false, true, false)
    }

    "only consider the selected appointments" in {
      reportCard(student)(
        Set(passed(cert), points(bonus, 1)),
        Set(failed(cert), points(bonus, 2)),
        Set(passed(cert), points(bonus, 4)),
        Set(passed(cert))
      )

      met(
        rule(cert, 1, 0),
        rule(cert, 1, 1),
        rule(cert, 2, 0, 2),
        rule(cert, 2, 0, 1),
        rule(cert, 2, 1, 2, 3),
        rule(cert, 3, 1, 2, 3),
        rule(bonus, 5, 0, 2),
        rule(bonus, 6, 0, 2)
      ) shouldBe List(true, false, true, false, true, false, true, false)
    }

    "count selected attendances like certificates" in {
      def card(pretest: Mark, certificates: Int) =
        Set(pretest, points(bonus, 9)) +: List.tabulate(6)(i =>
          Set(passed(att), if (i < certificates) passed(cert) else failed(cert))
        )
      val expected = List(
        (passed(att), 5) -> true,
        (failed(att), 5) -> true,
        (passed(att), 4) -> true,
        (failed(att), 4) -> false,
        (open(att), 4)   -> false,
        (passed(att), 3) -> false
      )
      expected.zip(students).foreach { case (((pretest, n), _), s) => reportCard(s)(card(pretest, n)*) }
      val pretest  = Some(List(0))
      val selected = rule(cert, 5, 1 to 6*).copy(attendanceEntries = pretest)
      // Whether all or selected certificates count makes no difference.
      for (rules <- List(List(selected), List(rule(cert, 5).copy(attendanceEntries = pretest)))) {
        store(rules*)
        rulesOf(labwork) shouldBe rules
        evaluate(overwrite = true) shouldBe Json.obj("passed" -> 3, "failed" -> 3)
        current shouldBe expected
          .zip(students)
          .map { case ((_, passes), s) => s.campusId -> (Some(passes), false) }
          .toMap
      }
      (preview(rule(cert, 5), selected, rule(cert, 2, 1, 2), rule(att, 7)) \ "met").as[List[Int]] shouldBe
        List(2, 3, 6, 3)
    }

    "not be met by a report card without the entry type" in {
      reportCard(student)(Set.empty, Set(passed(att)))
      met(rule(cert, 1), rule(att, 1)) shouldBe List(false, true)
      reportCard(students(1))(Set.empty)
      (preview(rule(att, 1)) \ "students").as[Int] shouldBe 2
    }
  }

  "The rules of a labwork" should {

    "be empty at first, replaced as a whole and returned with the appointments they can refer to" in {
      val first = rule(cert, 1, 0)
      val any   = rule(bonus, 100)
      reportCard(student)(Set(open(cert), open(att)), Set(open(cert)))
      reportCard(students(1))(Set(open(cert)), Set(open(bonus)), Set.empty)
      reportCard(student, sibling)(Set(open(att)))

      def entry(index: Int, types: String*) = Json.obj("index" -> index, "label" -> s"$index", "types" -> types)
      for (
        (lab, entries) <- List(
          labwork -> List(entry(0, att, cert), entry(1, bonus, cert)),
          sibling -> List(entry(0, att))
        )
      )
        overview()(lab.id) shouldBe
          Json.obj("id" -> lab.id, "label" -> lab.label, "rules" -> Json.arr(), "entries" -> entries)
      overview(otherCourse).keySet should contain noneOf (labwork.id, sibling.id)

      store(any)
      (overview()(labwork.id) \ "rules").get shouldBe Json.arr(Json.obj("entryType" -> bonus, "min" -> 100))
      store(first, any)
      rulesOf(labwork) shouldBe List(first, any)
      store()
      rulesOf(labwork) shouldBe Nil
    }

    "apply to all of the given labworks or to none" in {
      val agreed = List(rule(cert, 1, 0), rule(att, 1))
      val both   = Set(labwork.id, sibling.id)
      reportCard(student)(Set(open(cert), open(att)))
      reportCard(students(1), sibling)(Set(open(cert), open(att)))
      dao.updateRules(labwork.course, both, agreed).futureValue shouldBe 2
      List(labwork, sibling).map(rulesOf) shouldBe List(agreed, agreed)

      store(rule(att, 1))
      List(labwork, sibling).map(rulesOf) shouldBe List(List(rule(att, 1)), agreed)

      for (action <- List(dao.updateRules, dao.preview(_, _, _, employees.head.id)))
        async(action(labwork.course, both + foreign, List(rule(cert, 1))).failed)(
          _.getMessage should include("no entity found")
        )
      runAsyncSequence(types.filter(_.entryType === cert).delete)
      reportCard(students(2))(Set(open(cert)))
      for (action <- List(dao.updateRules, dao.preview(_, _, _, employees.head.id)))
        async(action(labwork.course, both, List(rule(cert, 1, 0))).failed)(
          _.getMessage shouldBe
            "Die Regel für Testat passt nicht zu den Terminen in den Notenheften von sibling."
        )
      List(labwork, sibling).map(rulesOf) shouldBe List(List(rule(att, 1)), agreed)
    }

    "be previewed for every labwork on its own" in {
      List(student, students(1)).foreach(reportCard(_)(Set(passed(cert)), Set(passed(cert))))
      reportCard(students(2))(Set(failed(cert)), Set(passed(cert)))
      // The same student does not pass here, whatever they achieved in the other labwork.
      reportCard(student, sibling)(Set(passed(cert)), Set(failed(cert)))
      insertResults(result(student, passed = true).copy(labwork = sibling.id))

      val rules = List(rule(cert, 1, 0), rule(cert, 2))
      val both  = previews(labwork, sibling)(rules*)
      both.view
        .mapValues(p => ((p \ "students").as[Int], (p \ "passed").as[Int], (p \ "met").as[List[Int]]))
        .toMap shouldBe
        Map(labwork.id -> (3, 2, List(2, 2)), sibling.id -> (1, 0, List(1, 0)))
      (both(sibling.id) \ "revoked").get shouldBe Json.arr(person(student))
      List(labwork, sibling).foreach(l => previews(l)(rules*)(l.id) shouldBe both(l.id))
    }

    "only refer to appointments that suit them" in {
      reportCard(student)(Set(passed(cert), passed(att)), Set(passed(att)), Set(passed(bonus)))
      val attendances = List(List(0), List(1, 0), List(2), List(3))
      for {
        invalid <- List(rule(cert, 1, 1), rule(cert, 1, 0, 1, 2)) ++
          attendances.map(indices => rule(cert, 1).copy(attendanceEntries = Some(indices)))
        action <- List(dao.updateRules, dao.preview(_, _, _, employees.head.id))
      }
        async(action(labwork.course, Set(labwork.id), List(rule(att, 1), invalid)).failed)(
          _.getMessage shouldBe
            s"Die Regel für Testat passt nicht zu den Terminen in den Notenheften von ${labwork.label}."
        )
      rulesOf(labwork) shouldBe Nil

      // The report cards may change after the rules were saved.
      val saved = rule(cert, 1, 0)
      store(saved)
      runAsyncSequence(types.filter(_.entryType === cert).delete)
      async(dao.evaluate(labwork.course, Set(labwork.id), List(saved), overwrite = true, employees.head.id).failed)(
        _.getMessage should include("Testat")
      )
      stored shouldBe empty
    }
  }

  "An evaluation" should {

    // Whether the student passed so far next to whether they meet the rules.
    val fresh     = List(students(0) -> true, students(1) -> false)
    val confirmed = List(students(2) -> true, students(3) -> false)
    val improved  = students(4)
    val revoked   = students(5)
    val decided   =
      List(result(students(6), passed = true, explicit = true), result(students(7), passed = false, explicit = true))

    def prepare(): Unit = {
      for (
        (s, passes) <- fresh ++ confirmed :+ (improved -> true) :+ (revoked -> false) :+ (students(
          6
        ) -> false) :+ (students(7) -> true)
      )
        reportCard(s)(Set(if (passes) passed(cert) else failed(cert)), Set(passed(cert)))
      reportCard(students(8), labworks(1))(Set(passed(cert)))
      insertResults(
        confirmed.map { case (s, passed) => result(s, passed) } ++ decided :+
          result(improved, passed = false) :+ result(revoked, passed = true)*
      )
      store(rule(cert, 1, 0), rule(cert, 1))
    }

    "skip those who passed and leave explicit decisions and unchanged results alone" in {
      prepare()
      evaluate() shouldBe Json.obj("passed" -> 5, "failed" -> 3)

      stored.filter(_.lastModified == long) should contain theSameElementsAs
        confirmed.map { case (s, passed) => result(s, passed) } ++ decided :+ result(revoked, passed = true)
      stored.filter(_.lastModified.after(long)).map(e => (e.student, e.passed, e.explicit)) should
        contain theSameElementsAs fresh.map { case (s, passed) => (s.id, passed, false) } :+ (improved.id, true, false)

      val all = stored
      evaluate()
      stored should contain theSameElementsAs all
    }

    "only take a pass away if it should overwrite" in {
      prepare()
      evaluate(overwrite = true) shouldBe Json.obj("passed" -> 4, "failed" -> 4)

      stored.filter(_.lastModified == long) should contain theSameElementsAs
        confirmed.map { case (s, passed) => result(s, passed) } ++ decided
      stored.filter(_.lastModified.after(long)).map(e => (e.student, e.passed, e.explicit)) should
        contain theSameElementsAs fresh.map { case (s, passed) => (s.id, passed, false) } ++
        List((improved.id, true, false), (revoked.id, false, false))
    }

    "be announced by a preview, which writes nothing" in {
      prepare()
      val before = stored

      preview(rule(cert, 1, 0), rule(cert, 1)) shouldBe Json.obj(
        "students" -> 8,
        "passed"   -> 4,
        "met"      -> List(4, 8),
        "added"    -> Json.obj("passed" -> 1, "failed" -> 1),
        "improved" -> List(person(improved)),
        "revoked"  -> List(person(revoked)),
        "explicit" -> 2,
        // The confirmed, the revoked and the explicit pass.
        "alreadyPassed" -> 3
      )
      stored should contain theSameElementsAs before
    }

    "need rules and a labwork of the course" in {
      reportCard(student)(Set(passed(cert)))
      val evaluator = employees.head.id
      async(dao.evaluate(labwork.course, Set(labwork.id), Nil, overwrite = false, evaluator).failed)(
        _.getMessage shouldBe noRules
      )
      async(dao.preview(labwork.course, Set(labwork.id), Nil, evaluator).failed)(_.getMessage shouldBe noRules)
      store(rule(cert, 1))
      async(dao.evaluate(otherCourse, Set(labwork.id), List(rule(cert, 1)), overwrite = true, evaluator).failed)(
        _.getMessage should include("no entity found")
      )
      async(dao.preview(otherCourse, Set(labwork.id), List(rule(cert, 1)), evaluator).failed)(
        _.getMessage should include("no entity found")
      )
      stored shouldBe empty
    }

    "only use the rules the evaluator agreed to" in {
      val agreed = List(rule(cert, 1, 0), rule(att, 1))
      reportCard(student)(Set(passed(cert), passed(att)))
      store(agreed.head)
      store(agreed*)
      for (outdated <- List(Nil, List(agreed.head), List(rule(cert, 1), rule(att, 1))))
        async(dao.evaluate(labwork.course, Set(labwork.id), outdated, overwrite = true, employees.head.id).failed)(
          _.getMessage should include("inzwischen geändert")
        )
      stored shouldBe empty
      evaluate()
      current shouldBe Map(student.campusId -> (Some(true), false))
    }

    "cover all of the given labworks or none" in {
      val agreed = List(rule(cert, 1, 0), rule(cert, 2))
      val both   = Set(labwork.id, sibling.id)
      reportCard(student)(Set(passed(cert)), Set(passed(cert)))
      // The same student does not pass here, whatever they achieved in the other labwork.
      reportCard(student, sibling)(Set(passed(cert)), Set(failed(cert)))
      reportCard(students(1), sibling)(Set(passed(cert)), Set(passed(cert)))
      dao.updateRules(labwork.course, both, agreed).futureValue shouldBe 2

      def evaluate(labworks: Set[UUID]) =
        dao.evaluate(labwork.course, labworks, agreed, overwrite = false, employees.head.id)
      async(evaluate(both + foreign).failed)(_.getMessage should include("no entity found"))
      store(agreed.head)
      async(evaluate(both).failed)(_.getMessage should include("inzwischen geändert"))
      stored shouldBe empty

      store(agreed*)
      async(evaluate(both))(json => Json.parse(json.value) shouldBe Json.obj("passed" -> 2, "failed" -> 1))
      stored.map(e => (e.labwork, e.student, e.passed)) should contain theSameElementsAs List(
        (labwork.id, student.id, true),
        (sibling.id, student.id, false),
        (sibling.id, students(1).id, true)
      )
    }

    "leave the evaluator to someone else" in {
      val mate = students(1)
      List(student, mate).foreach(reportCard(_)(Set(passed(cert))))
      store(rule(cert, 1))

      val announced = dao.preview(labwork.course, Set(labwork.id), List(rule(cert, 1)), student.id).futureValue
      (Json.parse(announced.value) \ 0 \ "added" \ "passed").as[Int] shouldBe 1
      evaluate(overwrite = true, evaluator = student) shouldBe Json.obj("passed" -> 1, "failed" -> 0)
      current shouldBe Map(student.campusId -> (None, false), mate.campusId -> (Some(true), false))
      evaluate(evaluator = mate)
      current(student.campusId) shouldBe (Some(true), false)
    }

    "have a preview before there are report cards" in {
      preview(rule(cert, 1), rule(bonus, 1)) shouldBe Json.obj(
        "students"      -> 0,
        "passed"        -> 0,
        "met"           -> List(0, 0),
        "added"         -> Json.obj("passed" -> 0, "failed" -> 0),
        "improved"      -> Json.arr(),
        "revoked"       -> Json.arr(),
        "explicit"      -> 0,
        "alreadyPassed" -> 0
      )
    }
  }

  "An explicit decision" should {

    def decide(student: UserDb, passed: Boolean) =
      dao.decide(labwork.course, labwork.id, student.id, passed).futureValue

    "outlast evaluations until it is withdrawn" in {
      reportCard(student)(Set(failed(cert)))
      store(rule(cert, 1))

      results(decide(student, passed = true)) shouldBe Map(student.campusId -> (Some(true), true))
      evaluate(overwrite = true)
      current shouldBe Map(student.campusId -> (Some(true), true))
      results(dao.withdraw(labwork.course, labwork.id, student.id).futureValue) shouldBe
        Map(student.campusId -> (None, false))
      evaluate()
      current shouldBe Map(student.campusId -> (Some(false), false))
      async(dao.withdraw(labwork.course, labwork.id, student.id).failed)(_.getMessage should include("no entity found"))
      stored.map(_.passed) shouldBe Seq(false)
    }

    "keep the date of a result it confirms" in {
      insertResults(result(student, passed = true))
      decide(student, passed = true)
      stored shouldBe Seq(result(student, passed = true, explicit = true))
      decide(student, passed = false)
      stored.map(e => (e.passed, e.explicit, e.lastModified.after(long))) shouldBe Seq((false, true, true))
    }

    "need a participant and a labwork of the course" in {
      reportCard(student)(Set(failed(cert)))
      insertResults(result(students(1), passed = true, explicit = true))
      async(dao.decide(labwork.course, labwork.id, students(2).id, passed = true).failed)(
        _.getMessage should include("no entity found")
      )
      async(dao.decide(otherCourse, labwork.id, student.id, passed = true).failed)(
        _.getMessage should include("no entity found")
      )
      async(dao.withdraw(otherCourse, labwork.id, students(1).id).failed)(
        _.getMessage should include("no entity found")
      )
      stored shouldBe Seq(result(students(1), passed = true, explicit = true))
    }
  }

  "The results of a labwork" should {

    "include everyone with a report card or a result" in {
      reportCard(student)(Set(passed(att)), Set(passed(att)))
      reportCard(students(1))(Set(passed(att)))
      reportCard(students(2), labworks(1))(Set(passed(att)))
      insertResults(result(students(1), passed = false), result(students(3), passed = true, explicit = true))

      async(dao.results(labwork.course, labwork.id))(json =>
        Json.parse(json.value).as[List[JsObject]] should contain theSameElementsAs List(
          (student, None, false),
          (students(1), Some(false), false),
          (students(3), Some(true), true)
        ).map {
          case (s, passed, explicit) =>
            Json.obj(
              "student"      -> person(s),
              "passed"       -> passed,
              "explicit"     -> explicit,
              "lastModified" -> passed.map(_ => "2020-01-01T12:30")
            )
        }
      )
      async(dao.results(otherCourse, labwork.id))(_.value shouldBe "[]")
    }

    "name the graduates for the examination office" in {
      val latest = Timestamp.valueOf("2020-02-01 08:05:00")
      insertResults(
        result(student, passed = true).copy(lastModified = latest),
        result(students(1), passed = false),
        result(students(2), passed = true, explicit = true),
        result(students(3), passed = false, explicit = true)
      )

      val course   = courses.find(_.id == labwork.course).get
      val lecturer = employees.find(_.id == course.lecturer).get
      val degree   = degrees.find(_.id == labwork.degree).get
      val header   =
        GraduatesLabwork(course.label, s"${lecturer.firstname} ${lecturer.lastname}", degree.label)
      async(dao.graduates(labwork.course, labwork.id))(
        _ shouldBe Seq(student -> latest, students(2) -> long).map {
          case (s, date) => header -> Graduate(s.lastname, s.firstname, s.registrationId.get, date.toLocalDateTime)
        }
      )
      async(dao.graduates(otherCourse, labwork.id))(_ shouldBe empty)
      // A passed exam must remain exportable after the student becomes a staff member.
      val number = "00123456"
      runAsyncSequence(TableQuery[UserTable].filter(_.id === student.id).map(_.registrationId).update(Some(number)))
      val staff =
        student.copy(status = database.helper.UserStatus.EmployeeStatus, enrollment = None, registrationId = None)
      async(app.injector.instanceOf(classOf[UserDao]).createOrUpdateWithBasicAuthority(staff))(_ => ())
      val graduates = dao.graduates(labwork.course, labwork.id).futureValue.map(_._2)
      graduates.head.registrationId shouldBe number
      val office  = service.sheet.ExaminationOfficeExport.createSheet(graduates, header, "First", "Last").get
      val summary = models.ReportCardSummary("cid", "Last", "First", number, 0, 0, 0)
      val cards   = service.sheet.ReportCardEntryExport.createSheet(Seq(summary), "course").get
      for ((sheet, registrationColumn) <- Seq(office -> 3, cards -> 4)) {
        scala.util.Using.resource(new org.apache.poi.hssf.usermodel.HSSFWorkbook(sheet.toInputStream)) { book =>
          book.getSheetAt(0).getRow(1).getCell(registrationColumn).getStringCellValue shouldBe number
        }
      }
    }
  }

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(
      TableQuery[DegreeTable].forceInsertAll(degrees),
      TableQuery[UserTable].forceInsertAll(employees ++ students),
      TableQuery[SemesterTable].forceInsertAll(semesters),
      TableQuery[RoomTable].forceInsertAll(rooms),
      TableQuery[CourseTable].forceInsertAll(courses),
      TableQuery[LabworkTable].forceInsertAll(sibling :: labworks)
    )
}
