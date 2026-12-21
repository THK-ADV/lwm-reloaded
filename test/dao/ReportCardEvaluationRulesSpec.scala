package dao

import java.sql.Date
import java.sql.Time
import java.sql.Timestamp
import java.util.UUID

import base.PostgresDbSpec
import database._
import models.Graduate
import models.GraduatesLabwork
import models.ReportCardEntryType._
import play.api.libs.json.JsObject
import play.api.libs.json.Json
import service.ReportCardEvaluationService.FastForwardValue
import service.ReportCardEvaluationService.FireValue

final class ReportCardEvaluationRulesSpec extends PostgresDbSpec {

  import AbstractDaoSpec._
  import profile.api._

  private val dao         = app.injector.instanceOf(classOf[ReportCardEvaluationDao])
  private val evaluations = TableQuery[ReportCardEvaluationTable]
  private val patterns    = TableQuery[ReportCardEvaluationPatternTable]
  private val cards       = TableQuery[ReportCardEntryTable]
  private val types       = TableQuery[ReportCardEntryTypeTable]

  private val labwork     = labworks.head
  private val otherCourse = courses.find(_.id != labwork.course).get.id
  private val student     = students.head
  private val long        = Timestamp.valueOf("2020-01-01 12:30:00")

  private val att   = Attendance.entryType
  private val cert  = Certificate.entryType
  private val bonus = Bonus.entryType

  protected override def beforeEach(): Unit = {
    super.beforeEach()
    runAsyncSequence(evaluations.delete, patterns.delete, types.delete, cards.delete)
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

  private def pattern(entryType: String, min: Int, property: String = "bool") =
    ReportCardEvaluationPatternDb(labwork.id, entryType, min, property)

  private def insertPatterns(all: ReportCardEvaluationPatternDb*) = runAsyncSequence(patterns.forceInsertAll(all))

  private def evaluation(label: String, bool: Boolean, int: Int, student: UserDb = student) =
    ReportCardEvaluationDb(student.id, labwork.id, label, bool, int, long)

  private def insertEvaluations(all: ReportCardEvaluationDb*) = runAsyncSequence(evaluations.forceInsertAll(all))

  private def evaluate() = async(dao.evaluate(labwork.course, labwork.id))(_ => ())

  private def results(student: UserDb = student)(expected: (String, (Boolean, Int))*) =
    runAsync(evaluations.filter(_.user === student.id).result)(
      _.map(e => e.label -> (e.bool, e.int)) should contain theSameElementsAs expected
    )

  "Evaluating a labwork" should {

    "count passed cards and sum up all points of the cards with the entry type" in {
      reportCard(student)(
        Set(passed(att), passed(cert)),
        Set(passed(att), failed(cert)),
        Set(passed(att), (cert, Some(true), 3), points(bonus, 10)),
        Set(passed(att), points(bonus, 5)),
        Set(open(att), points(cert, 100))
      )
      insertPatterns(
        pattern(att, 4),
        pattern(cert, 3),
        pattern(bonus, 18, "int"),
        pattern(Supplement.entryType, 0)
      )

      evaluate()
      results()(
        att                  -> (true, 4),
        cert                 -> (false, 2),
        bonus                -> (true, 18),
        Supplement.entryType -> (true, 0)
      )
    }

    "sum equal integer points from different entry types on the same card" in {
      reportCard(student)(Set(points(cert, 3), points(bonus, 3)))
      insertPatterns(pattern(bonus, 6, "int"))

      evaluate()
      results()(bonus -> (true, 6))
    }

    "fail everything which is open and ignore what no pattern asks for" in {
      reportCard(student)(Set(open(att), passed(cert)), Set(open(att), points(bonus, 0)))
      insertPatterns(
        pattern(att, 1),
        pattern(cert, 1).copy(invalidated = Some(long)),
        pattern(bonus, 1, "int").copy(labwork = labworks(1).id)
      )

      evaluate()
      results()(att -> (false, 0))
    }

    "evaluate each student on their own and leave other labworks alone" in {
      reportCard(student)(Set(passed(cert)))
      reportCard(students(1))(Set(failed(cert)))
      reportCard(students(2), labworks(1))(Set(passed(cert)))
      insertPatterns(pattern(cert, 1))

      evaluate()
      results()(cert            -> (true, 1))
      results(students(1))(cert -> (false, 0))
      results(students(2))()
    }

    "write changes only and keep the id of a changed evaluation" in {
      reportCard(student)(Set(passed(att), passed(cert), points(bonus, 10)), Set(passed(att), passed(cert)))
      insertPatterns(pattern(att, 2), pattern(cert, 2), pattern(bonus, 10, "int"))
      val unchanged = evaluation(att, bool = true, 2)
      val outdated  = evaluation(cert, bool = false, 1)
      insertEvaluations(unchanged, outdated)

      evaluate()
      runAsync(evaluations.result) { all =>
        val byLabel = all.map(e => e.label -> e).toMap
        all.size shouldBe 3
        byLabel(att) shouldBe unchanged
        (byLabel(cert).id, byLabel(cert).bool, byLabel(cert).int) shouldBe (outdated.id, true, 2)
        byLabel(cert).lastModified.after(long) shouldBe true
        (byLabel(bonus).bool, byLabel(bonus).int) shouldBe (true, 10)

        evaluate()
        runAsync(evaluations.result)(_ should contain theSameElementsAs all)
      }
    }

    "never overwrite explicitly granted results" in {
      reportCard(student)(Set(failed(att), failed(cert)))
      reportCard(students(1))(Set(passed(att), passed(cert)))
      insertPatterns(pattern(att, 1), pattern(cert, 1))
      val explicit = List(att, cert, bonus).flatMap(label =>
        List(evaluation(label, bool = true, FastForwardValue), evaluation(label, bool = false, FireValue, students(1)))
      )
      insertEvaluations(explicit*)

      evaluate()
      runAsync(evaluations.result)(_ should contain theSameElementsAs explicit)
    }

    "require both patterns of an entry type, repeatedly" in {
      reportCard(student)(Set((cert, Some(true), 1)))
      insertPatterns(pattern(cert, 1), pattern(cert, 5, "int"))

      evaluate()
      results()(cert -> (false, 1))
      evaluate()
      results()(cert -> (false, 1))
    }

    "reject labworks without patterns or of another course" in {
      reportCard(student)(Set(passed(cert)))
      async(dao.evaluate(labwork.course, labwork.id).failed)(_.getMessage shouldBe "no eval pattern defined")
      insertPatterns(pattern(cert, 1))
      async(dao.evaluate(otherCourse, labwork.id).failed)(_.getMessage should include("no entity found"))
      runAsync(evaluations.length.result)(_ shouldBe 0)
    }
  }

  "The results of a labwork" should {

    "combine all evaluations of a student" in {
      val latest = Timestamp.valueOf("2020-02-01 08:05:00")
      insertEvaluations(
        evaluation(att, bool = true, 4).copy(lastModified = latest),
        evaluation(cert, bool = true, FastForwardValue),
        evaluation(att, bool = true, 4, students(1)),
        evaluation(cert, bool = false, 1, students(1)),
        evaluation(att, bool = true, FastForwardValue, students(2)),
        evaluation(cert, bool = true, FastForwardValue, students(2)),
        evaluation(att, bool = false, FireValue, students(3)),
        evaluation(att, bool = true, 1, students(4)).copy(invalidated = Some(long))
      )

      def result(student: UserDb, passed: Boolean, lastModified: String, kind: Option[String]) =
        Json.obj(
          "student" -> Json.obj(
            "id"        -> student.id,
            "campusId"  -> student.campusId,
            "lastname"  -> student.lastname,
            "firstname" -> student.firstname
          ),
          "passed"       -> passed,
          "lastModified" -> lastModified,
          "kind"         -> kind
        )

      async(dao.results(labwork.course, labwork.id))(json =>
        Json.parse(json.value).as[List[JsObject]] should contain theSameElementsAs List(
          result(student, passed = true, "2020-02-01T08:05", None),
          result(students(1), passed = false, "2020-01-01T12:30", None),
          result(students(2), passed = true, "2020-01-01T12:30", Some("fastForward")),
          result(students(3), passed = false, "2020-01-01T12:30", Some("fire"))
        )
      )
      async(dao.results(otherCourse, labwork.id))(_.value shouldBe "[]")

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
      TableQuery[LabworkTable].forceInsertAll(labworks)
    )
}
