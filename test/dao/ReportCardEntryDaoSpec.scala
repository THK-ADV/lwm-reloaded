package dao

import java.util.UUID

import base.DateGenerator
import base.PostgresDbSpec
import database._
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
      dao.rescheduledQuery.delete,
      dao.entryTypeQuery.delete,
      dao.tableQuery.delete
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

      val lab   = labs.head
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

      val ordinary  = card(students.head, lab, 0, slot)
      val second    = card(students.head, lab, 1, otherDay)
      val movedOut  = card(students(1), lab, 0, slot)
      val movedIn   = card(students(2), lab, 1, otherDay)
      val stranger  = card(students(3), lab, 0, slot)
      val removed   = card(students(4), lab, 0, slot).copy(invalidated = Some(slot.lastModified))
      val entryType = ReportCardEntryTypeDb(ordinary.id, "Testat", Some(true), 3)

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
        dao.tableQuery.forceInsertAll(List(ordinary, second, movedOut, movedIn, stranger, removed)),
        dao.entryTypeQuery.forceInsert(entryType),
        // The latest move decides: the last card was first moved away and then into this slot.
        dao.rescheduledQuery.forceInsertAll(
          List(move(movedOut, otherDay, 1), move(movedIn, slot, 3), move(movedIn, otherDay, 2))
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
            "systemId"  -> students.head.systemId,
            "lastname"  -> students.head.lastname,
            "firstname" -> students.head.firstname
          ),
          "entryTypes" -> Json.arr(
            Json.obj("id" -> entryType.id, "entryType" -> "Testat", "bool" -> true, "int" -> 3)
          )
        )
      }

      val otherCourse = courses.find(_.id != lab.course).get.id
      async(dao.participantsOf(otherCourse, slot.id))(_.value shouldBe "[]")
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
