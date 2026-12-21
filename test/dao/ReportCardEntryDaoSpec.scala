package dao

import java.sql.Timestamp
import java.time.LocalDate
import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.util.Success

import base.DateGenerator
import base.PostgresDbSpec
import database._
import models.ReportCardEntryDescription
import models.ReportCardSummary
import play.api.libs.json.JsObject
import play.api.libs.json.Json

class ReportCardEntryDaoSpec extends PostgresDbSpec with DateGenerator {

  import scala.util.Random.shuffle

  import AbstractDaoSpec._
  import profile.api._
  import utils.date.DateTimeOps.LocalDateConverter
  import utils.date.DateTimeOps.LocalTimeConverter

  private val dao = app.injector.instanceOf(classOf[ReportCardEntryDao])

  private val labs = populateLabworks(5)(semesters.take(3), courses.take(3), degrees.take(3))

  protected override def beforeEach(): Unit = {
    super.beforeEach()

    runAsyncSequence(
      TableQuery[AnnotationTable].delete,
      TableQuery[ReportCardRescheduledTable].delete,
      dao.entryTypeQuery.delete,
      dao.tableQuery.delete,
      TableQuery[ScheduleEntryTable].delete,
      TableQuery[GroupMembershipTable].delete,
      TableQuery[GroupTable].delete,
      TableQuery[AssignmentEntryTypeTable].delete,
      TableQuery[AssignmentEntryTable].delete
    )
  }

  private val lab         = labs.head
  private val otherCourse = courses.find(_.id != lab.course).get.id
  private val day         = LocalDate.now.plusDays(30)

  private def cardOn(date: LocalDate, hour: Int, index: Int = 0)(student: UserDb, labwork: LabworkDb = lab) =
    ReportCardEntryDb(
      student.id,
      labwork.id,
      s"Aufgabe ${index + 1}",
      date.sqlDate,
      localTime(hour).sqlTime,
      localTime(hour + 1).sqlTime,
      rooms.head.id,
      Set.empty,
      index
    )

  private def removed(card: ReportCardEntryDb) = card.copy(invalidated = Some(card.lastModified))

  private def move(card: ReportCardEntryDb, to: ReportCardEntryDb, minute: Int = 0) =
    ReportCardRescheduledDb(
      card.id,
      to.date,
      to.start,
      to.end,
      to.room,
      Some("Krankheit"),
      Timestamp.valueOf(day.atTime(12, minute))
    )

  private def insertCards(cards: ReportCardEntryDb*)(types: ReportCardEntryTypeDb*) =
    runAsyncSequence(dao.tableQuery.forceInsertAll(cards), dao.entryTypeQuery.forceInsertAll(types))

  private def validCards =
    dao.get(List(_.labwork === lab.id))

  /** Two groups with two appointments each. They are not inserted in chronological order. */
  private def schedule(assignments: Int) = {
    val groups = List(
      GroupDb("A", lab.id, students.take(2).map(_.id).toSet),
      GroupDb("B", lab.id, Set(students(2).id))
    )
    val entries = for {
      (group, hour) <- groups.zip(List(8, 10))
      offset        <- List(7, 0)
    } yield ScheduleEntryDb(
      lab.id,
      localTime(hour).sqlTime,
      localTime(hour + 1).sqlTime,
      day.plusDays(offset).sqlDate,
      rooms.head.id,
      Set.empty,
      group.id
    )
    val exercises =
      (0 until assignments).reverse.map(i => AssignmentEntryDb(lab.id, i, s"Aufgabe ${i + 1}", Set.empty, 1))
    val deleted = entries.head.copy(invalidated = Some(entries.head.lastModified), id = UUID.randomUUID)

    runAsyncSequence(
      TableQuery[GroupTable].forceInsertAll(groups),
      TableQuery[GroupMembershipTable].forceInsertAll(groups.flatMap(g => g.members.map(GroupMembership(g.id, _)))),
      TableQuery[ScheduleEntryTable].forceInsertAll(deleted :: entries),
      TableQuery[AssignmentEntryTable].forceInsertAll(exercises),
      TableQuery[AssignmentEntryTypeTable].forceInsertAll(
        exercises.map(e => AssignmentEntryTypeDb(e.id, "Testat")) ++
          exercises.filter(_.index == 1).map(e => AssignmentEntryTypeDb(e.id, "Bonus"))
      )
    )
  }

  "A ReportCardEntryDaoSpec" should {

    "return the participants of an appointment with their annotations and moves" in {
      def card(student: UserDb, lab: LabworkDb, index: Int, slot: ScheduleEntryDb) =
        ReportCardEntryDb(
          student.id,
          lab.id,
          s"$index",
          slot.date,
          slot.start,
          slot.end,
          slot.room,
          Set.empty,
          index
        )

      val date  = localDate(2026, 10, 1)
      val group = GroupDb("A", lab.id, Set.empty)
      val slot  = ScheduleEntryDb(
        lab.id,
        localTime(8).sqlTime,
        localTime(9, 30).sqlTime,
        date.sqlDate,
        rooms.head.id,
        Set(employees.head.id),
        group.id
      )
      val otherDay = slot.copy(date = date.plusDays(7).sqlDate, id = UUID.randomUUID)

      val sibling     = lab.copy(id = UUID.randomUUID)
      val foreign     = lab.copy(course = otherCourse, id = UUID.randomUUID)
      val sameSlot    = card(students.head, sibling, 0, slot)
      val foreignMove = card(students(3), foreign, 0, otherDay)
      val ordinary    = card(students.head, lab, 0, slot)
      val second      = card(students.head, lab, 1, otherDay)
      val movedOut    = card(students(1), lab, 0, slot)
      val movedIn     = card(students(2), sibling, 1, otherDay)
      val stranger    = card(students(3), lab, 0, slot)
      val removed     = card(students(4), lab, 0, slot).copy(invalidated = Some(slot.lastModified))
      val entryType   = ReportCardEntryTypeDb(ordinary.id, "Testat", Some(true), 3)

      def move(card: ReportCardEntryDb, to: ScheduleEntryDb, minute: Int) =
        ReportCardRescheduledDb(
          card.id,
          to.date,
          to.start,
          to.end,
          to.room,
          lastModified = java.sql.Timestamp.valueOf(date.atTime(12, minute))
        )

      val notes = List(ordinary, second).map(c => AnnotationDb(c.id, employees.head.id, "note")) :+
        AnnotationDb(ordinary.id, employees(1).id, "old", invalidated = Some(slot.lastModified))

      runAsyncSequence(
        TableQuery[LabworkTable].forceInsertAll(List(sibling, foreign)),
        dao.tableQuery.forceInsertAll(
          List(ordinary, second, movedOut, movedIn, stranger, removed, sameSlot, foreignMove)
        ),
        dao.entryTypeQuery.forceInsert(entryType),
        // The latest move decides: the last card was first moved away and then into this slot.
        TableQuery[ReportCardRescheduledTable].forceInsertAll(
          List(
            move(movedOut, otherDay, 1),
            move(movedIn, slot, 3),
            move(movedIn, otherDay, 2),
            move(foreignMove, slot, 1),
            move(second, slot, 1).copy(invalidated = Some(slot.lastModified))
          )
        ),
        TableQuery[GroupTable].forceInsert(group),
        TableQuery[GroupMembershipTable]
          .forceInsertAll(List(ordinary, movedOut, removed).map(c => GroupMembership(group.id, c.student))),
        TableQuery[ScheduleEntryTable].forceInsertAll(List(slot, otherDay)),
        TableQuery[AnnotationTable].forceInsertAll(notes)
      )

      async(dao.participantsOf(lab.course, slot.id)) { json =>
        val rows = Json.parse(json.value).as[List[JsObject]].map(r => (r \ "entry" \ "id").as[UUID] -> r).toMap
        rows.view
          .mapValues(r => ((r \ "annotations").as[Int], (r \ "moved").asOpt[String]))
          .toMap shouldBe Map(
          ordinary.id -> (2, None),
          movedOut.id -> (0, Some("out")),
          movedIn.id  -> (0, Some("in"))
        )
        (rows(ordinary.id) \ "entry").get shouldBe Json.obj(
          "id"              -> ordinary.id,
          "label"           -> "0",
          "assignmentIndex" -> 0,
          "labwork"         -> Json.obj("course" -> lab.course),
          "student"         -> Json.obj(
            "id"        -> students.head.id,
            "campusId"  -> students.head.campusId,
            "lastname"  -> students.head.lastname,
            "firstname" -> students.head.firstname
          ),
          "entryTypes" -> Json.arr(
            Json.obj("id" -> entryType.id, "entryType" -> "Testat", "bool" -> true, "int" -> 3)
          )
        )
      }

      async(dao.participantsOf(otherCourse, slot.id))(_.value shouldBe "[]")
      runAsyncSequence(
        TableQuery[ScheduleEntryTable].filter(_.id === slot.id).map(_.invalidated).update(Some(slot.lastModified))
      )
      async(dao.participantsOf(lab.course, slot.id))(_.value shouldBe "[]")
    }

    "return the report card of the student with moves and annotations" in {
      val student     = students.head
      val second      = cardOn(day, 8, index = 1)(student)
      val first       = cardOn(day.minusDays(7), 8)(student)
      val testat      = ReportCardEntryTypeDb(first.id, "Testat", Some(true), 0)
      val target      = cardOn(day, 10)(student)
      val earlierMove = move(first, target, minute = 1)
      val laterMove   = move(first, second, minute = 2)
      val note        = AnnotationDb(
        first.id,
        employees.head.id,
        "note",
        Timestamp.valueOf(day.atTime(9, 30))
      )
      insertCards(
        second,
        first,
        removed(target),
        cardOn(day, 8)(students(1)),
        cardOn(day, 8)(student, labs.find(_.id != lab.id).get)
      )(testat)
      runAsyncSequence(
        TableQuery[ReportCardRescheduledTable].forceInsertAll(List(laterMove, earlierMove)),
        TableQuery[AnnotationTable]
          .forceInsertAll(List(note, note.copy(id = UUID.randomUUID, invalidated = Some(note.lastModified))))
      )

      async(dao.ofStudent(student.id, lab.id)) { json =>
        val rows = Json.parse(json.value).as[List[JsObject]]
        rows.map(r => (r \ "entry" \ "id").as[UUID]) shouldBe List(first.id, second.id)
        (rows.head \ "entry").get shouldBe Json.obj(
          "id"              -> first.id,
          "label"           -> "Aufgabe 1",
          "assignmentIndex" -> 0,
          "date"            -> day.minusDays(7).toString,
          "start"           -> "08:00:00",
          "end"             -> "09:00:00",
          "room"            -> Json.obj("id" -> rooms.head.id, "label" -> rooms.head.label),
          "labwork"         -> Json.obj("label" -> lab.label, "course" -> lab.course),
          "entryTypes"      -> Json.arr(Json.obj("id" -> testat.id, "entryType" -> "Testat", "bool" -> true, "int" -> 0))
        )
        (rows.head \ "reschedules").as[Seq[JsObject]].map(m => (m \ "id").as[UUID]) shouldBe
          Seq(earlierMove.id, laterMove.id)
        (rows.head \ "reschedules" \ 0 \ "start").as[String] shouldBe "10:00:00"
        (rows.head \ "reschedules" \ 0 \ "lastModified").as[String] shouldBe s"${day}T12:01"
        (rows.head \ "annotations").get shouldBe Json.arr(
          Json.obj(
            "id"     -> note.id,
            "author" -> Json.obj(
              "id"        -> employees.head.id,
              "campusId"  -> employees.head.campusId,
              "lastname"  -> employees.head.lastname,
              "firstname" -> employees.head.firstname
            ),
            "message"      -> "note",
            "lastModified" -> s"${day}T09:30"
          )
        )
        (rows(1) \ "reschedules").get shouldBe Json.arr()
        (rows(1) \ "annotations").get shouldBe Json.arr()
      }
      async(dao.ofStudent(students(3).id, lab.id))(_.value shouldBe "[]")
    }

    "return the students who have a report card in the labwork" in {
      insertCards(
        cardOn(day, 8)(students.head),
        cardOn(day, 8, index = 1)(students.head),
        cardOn(day, 8)(students(1)),
        removed(cardOn(day, 8)(students(2)))
      )()

      async(dao.studentsOf(lab.course, lab.id)) { json =>
        Json.parse(json.value).as[Set[JsObject]] shouldBe students
          .take(2)
          .map(s => Json.obj("id" -> s.id, "campusId" -> s.campusId))
          .toSet
      }
      async(dao.studentsOf(otherCourse, lab.id))(_.value shouldBe "[]")
    }

    "keep historical cards but exclude unlinked students from CampusID batch selection" in {
      val student = students.head
      val field   = TableQuery[UserTable].filter(_.id === student.id).map(_.campusId)
      insertCards(cardOn(day, 8)(student))()
      runAsyncSequence(field.update(None))
      try {
        async(dao.studentsOf(lab.course, lab.id))(_.value shouldBe "[]")
        async(dao.summaries(lab.course, lab.id))(_.map(_._2.campusId) shouldBe Seq(""))
      } finally runAsyncSequence(field.update(Some(student.campusId)))
    }

    "count cards, attendances and certificates per assignment" in {
      val cards   = students.take(3).map(cardOn(day, 8)(_)) :+ cardOn(day, 8, index = 1)(students.head)
      val deleted = removed(cardOn(day, 8)(students(3)))
      insertCards(deleted :: cards*)(
        ReportCardEntryTypeDb(cards.head.id, "Anwesenheitspflichtig", Some(true)),
        ReportCardEntryTypeDb(cards.head.id, "Testat", Some(true)),
        ReportCardEntryTypeDb(cards(1).id, "Anwesenheitspflichtig", Some(true)),
        ReportCardEntryTypeDb(cards(1).id, "Testat", Some(false)),
        ReportCardEntryTypeDb(cards(2).id, "Anwesenheitspflichtig", None),
        ReportCardEntryTypeDb(deleted.id, "Testat", Some(true))
      )
      val course   = courses.find(_.id == lab.course).get
      val semester = semesters.find(_.id == lab.semester).get

      def expected(course: CourseDb, labworks: JsObject*) =
        Json.obj("course" -> course.abbreviation, "semester" -> semester.abbreviation, "labworks" -> labworks)

      async(dao.statistics(course.id, semester.id))(
        _.map(json => Json.parse(json.value)).value shouldBe expected(
          course,
          Json.obj(
            "label"       -> lab.label,
            "assignments" -> Json.arr(
              Json.obj("index" -> 0, "total" -> 3, "attended" -> 2, "certified" -> 1),
              Json.obj("index" -> 1, "total" -> 1, "attended" -> 0, "certified" -> 0)
            )
          )
        )
      )
      async(dao.statistics(otherCourse, semester.id))(
        _.map(json => Json.parse(json.value)).value shouldBe expected(courses.find(_.id == otherCourse).get)
      )
      async(dao.statistics(UUID.randomUUID, semester.id))(_ shouldBe None)
    }

    "count ordinary and rescheduled members of upcoming slots" in {
      val early      = students.take(3).map(cardOn(day, 8)(_))
      val late       = cardOn(day, 10)(students(3))
      val past       = cardOn(LocalDate.now.minusDays(1), 8)(students(4))
      val customSlot = cardOn(day, 14)(students(5))
      insertCards(removed(cardOn(day, 8)(students(6))) :: late :: past :: early*)()
      runAsyncSequence(
        TableQuery[ReportCardRescheduledTable].forceInsertAll(
          List(
            move(early.head, late),
            move(past, late),
            // Moved away and back again, which counts once.
            move(early(1), customSlot, minute = 1),
            move(early(1), early(1), minute = 2)
          )
        )
      )

      async(dao.rescheduleCandidates(lab.course, lab.semester)) { json =>
        def slot(start: Int, members: Int) =
          Json.obj(
            "date"    -> day.toString,
            "start"   -> f"$start%02d:00:00",
            "end"     -> f"${start + 1}%02d:00:00",
            "room"    -> Json.obj("id" -> rooms.head.id, "label" -> rooms.head.label),
            "members" -> members
          )
        Json.parse(json.value) shouldBe Json.arr(slot(8, 3), slot(10, 3))
      }
      async(dao.rescheduleCandidates(otherCourse, lab.semester))(_.value shouldBe "[]")
    }

    "summarise what each student has achieved" in {
      val ada = students.head
      val bob = students(1)
      val a0  = cardOn(day, 8)(ada)
      val a1  = cardOn(day, 8, index = 1)(ada)
      val b0  = cardOn(day, 8)(bob)
      insertCards(b0, a0, a1)(
        ReportCardEntryTypeDb(a0.id, "Anwesenheitspflichtig", Some(true)),
        ReportCardEntryTypeDb(a1.id, "Anwesenheitspflichtig", Some(true)),
        ReportCardEntryTypeDb(a0.id, "Testat", Some(true), 2),
        ReportCardEntryTypeDb(a0.id, "Bonus", None, 5),
        ReportCardEntryTypeDb(a1.id, "Testat", Some(false), 100)
      )

      def summary(student: UserDb, attendances: Int, certificates: Int, bonus: Int) =
        lab.label -> ReportCardSummary(
          student.campusId,
          student.lastname,
          student.firstname,
          student.registrationId.get,
          attendances,
          certificates,
          bonus
        )

      async(dao.summaries(lab.course, lab.id))(_ shouldBe Seq(summary(ada, 2, 1, 7), summary(bob, 0, 0, 0)))
      async(dao.summaries(otherCourse, lab.id))(_ shouldBe empty)
    }

    "create report cards from the schedule in chronological order" in {
      schedule(assignments = 2)

      async(dao.createFromSchedule(lab.course, lab.id))(_ shouldBe 3)
      async(validCards) { cards =>
        cards.map(c => (c.student, c.assignmentIndex, c.label, c.date, c.start, c.end, c.room)) should
          contain theSameElementsAs (for {
            (student, hour) <- students.take(3).map(_.id).zip(List(8, 8, 10))
            (index, offset) <- List(0 -> 0, 1 -> 7)
          } yield (
            student,
            index,
            s"Aufgabe ${index + 1}",
            day.plusDays(offset),
            localTime(hour),
            localTime(hour + 1),
            rooms.head.id
          ))
        cards.map(c => c.assignmentIndex -> c.entryTypes.map(t => (t.entryType, t.bool, t.int))).toSet shouldBe Set(
          0 -> Set(("Testat", None, 0)),
          1 -> Set(("Testat", None, 0), ("Bonus", None, 0))
        )
      }
    }

    "not create report cards twice, for another course or for an incomplete schedule" in {
      def rejected(course: UUID, message: String) =
        async(dao.createFromSchedule(course, lab.id).failed)(_.getMessage should include(message))

      rejected(lab.course, "can't generate")
      schedule(assignments = 3)
      rejected(lab.course, "can't distribute 3 assignment entries over 4 schedule entries")
      rejected(otherCourse, "no entity found")
      async(validCards)(_ shouldBe empty)

      insertCards(cardOn(day, 8)(students(3)))()
      rejected(lab.course, "already has report cards")
      async(validCards)(_.size shouldBe 1)
    }

    "create report cards once if requested concurrently" in {
      schedule(assignments = 2)

      async(
        Future.traverse(1 to 4)(_ => dao.createFromSchedule(lab.course, lab.id).transform(r => Success(r.toOption)))
      )(
        _.flatten shouldBe Seq(3)
      )
      async(validCards)(_.size shouldBe 6)
    }

    "extend every report card in the given order" in {
      insertCards(
        cardOn(day, 8)(students.head),
        cardOn(day, 8, index = 1)(students.head),
        cardOn(day, 8)(students(1)),
        removed(cardOn(day, 8)(students(2)))
      )()
      def description(label: String, types: String*) =
        ReportCardEntryDescription(label, day, localTime(14, 15), localTime(15, 45), rooms(1).id, types.toSet)
      val descriptions = List(description("Nachtestat", "Testat", "Bonus"), description("Gespräch"))

      async(dao.extend(otherCourse, lab.id, descriptions).failed)(_.getMessage should include("no entity found"))
      async(dao.extend(lab.course, lab.id, descriptions))(_ shouldBe 4)
      async(validCards) { cards =>
        val added = cards.filter(_.room == rooms(1).id)
        added.map(c => (c.student, c.assignmentIndex, c.label, c.entryTypes.map(_.entryType))) should
          contain theSameElementsAs Seq(
            (students.head.id, 2, "Nachtestat", Set("Testat", "Bonus")),
            (students.head.id, 3, "Gespräch", Set.empty),
            (students(1).id, 1, "Nachtestat", Set("Testat", "Bonus")),
            (students(1).id, 2, "Gespräch", Set.empty)
          )
        added.map(c => (c.date, c.start, c.end)).toSet shouldBe Set((day, localTime(14, 15), localTime(15, 45)))
      }
    }

    "invalidate the report cards of a labwork only" in {
      val mine  = students.take(2).map(cardOn(day, 8)(_))
      val other = cardOn(day, 8)(students.head, labs.find(_.id != lab.id).get)
      insertCards(other :: mine*)((other :: mine).map(c => ReportCardEntryTypeDb(c.id, "Testat"))*)

      async(dao.invalidateOf(otherCourse, lab.id))(_ shouldBe 0)
      async(dao.invalidateOf(lab.course, lab.id))(_ shouldBe 2)
      async(dao.invalidateOf(lab.course, lab.id))(_ shouldBe 0)
      runAsync(dao.tableQuery.filter(_.invalidated.isEmpty).map(_.id).result)(_ shouldBe Seq(other.id))
      runAsync(dao.tableQuery.length.result)(_ shouldBe 3)
      runAsync(dao.entryTypeQuery.map(_.reportCardEntry).result)(_ shouldBe Seq(other.id))
    }

    "return email addresses of attendees in given labwork" in {
      val entries = for {
        l <- labs
        s <- shuffle(students).take(20)
      } yield ReportCardEntryDb(
        s.id,
        l.id,
        "",
        randomLocalDate.sqlDate,
        randomLocalTime.sqlTime,
        randomLocalTime.sqlTime,
        randomRoom.id,
        Set.empty
      )
      val labwork = labs(2).id

      async(dao.createMany(entries))(_ => ())
      async(dao.attendeeEmailAddressesOf(labwork)) { emails =>
        val s = entries.filter(_.labwork == labwork).map(_.student)
        emails should contain theSameElementsAs students.filter(u => s.contains(u.id)).map(_.email)
      }
      async(dao.attendeeEmailAddressesOf(UUID.randomUUID))(_ shouldBe empty)
    }

    "return number of students" in {
      val ls    = labs.take(2)
      val studs = List(students.take(20), students.slice(20, 40))

      def cards(students: List[List[UserDb]]) = {
        def go(labwork: UUID, student: UUID) =
          ReportCardEntryDb(
            student,
            labwork,
            "",
            randomLocalDate.sqlDate,
            randomLocalTime.sqlTime,
            randomLocalTime.sqlTime,
            randomRoom.id,
            Set.empty
          )

        students
          .zip(ls)
          .flatMap {
            case (user, lab) => user.map(u => go(lab.id, u.id))
          }
      }

      val reportCards = cards(studs)

      async(dao.createMany(reportCards))(_ => ())
      async(dao.numberOfStudents(ls.head.course, ls.head.id))(_ shouldBe 20)
      async(dao.numberOfStudents(ls(1).course, ls(1).id))(_ shouldBe 20)
    }
  }

  protected override def dependencies: profile.api.DBIOAction[Unit, profile.api.NoStream, Effect.Write] =
    DBIO.seq(
      TableQuery[DegreeTable].forceInsertAll(degrees),
      TableQuery[UserTable].forceInsertAll(employees ++ students),
      TableQuery[SemesterTable].forceInsertAll(semesters),
      TableQuery[RoomTable].forceInsertAll(rooms),
      TableQuery[CourseTable].forceInsertAll(courses),
      TableQuery[LabworkTable].forceInsertAll(labs)
    )
}
