package dao

import java.util.UUID

import scala.concurrent.Future

import base.DateGenerator
import base.PostgresDbSpec
import dao.helper.ModelAlreadyExists
import dao.helper.NoEntityFound
import dao.helper.TableFilter.labworkFilter
import database._
import models._
import models.genesis.PlannedEntry
import models.genesis.PlannedGroup
import models.genesis.SchedulePlan
import models.helper.Applicant
import models.helper.GroupMember
import play.api.libs.json.JsArray
import play.api.libs.json.JsObject
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import utils.date.DateTimeOps._

/** The statements behind the labwork chain: applications, assignments, timetable, groups and schedule. */
final class LabworkChainDaoSpec extends PostgresDbSpec with DateGenerator {

  import AbstractDaoSpec._
  import profile.api._

  private val scheduleDao    = app.injector.instanceOf(classOf[ScheduleEntryDao])
  private val timetableDao   = app.injector.instanceOf(classOf[TimetableDao])
  private val assignmentDao  = app.injector.instanceOf(classOf[AssignmentEntryDao])
  private val applicationDao = app.injector.instanceOf(classOf[LabworkApplicationDao])
  private val groupDao       = app.injector.instanceOf(classOf[GroupDao])

  private val List(course, otherCourse) = courses.take(2): @unchecked

  private val lab      = LabworkDb("lab", "", semesters.head.id, course.id, degrees.head.id, subscribable = true)
  private val sibling  = lab.copy(label = "sibling", id = UUID.randomUUID)
  private val foreign  = lab.copy(label = "foreign", course = otherCourse.id, id = UUID.randomUUID)
  private val day      = localDate(2026, 3, 29) // summer time starts
  private val lecturer = employees.head

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(
      TableQuery[DegreeTable].forceInsertAll(degrees),
      TableQuery[UserTable].forceInsertAll(employees ++ students.map(_.copy(enrollment = Some(lab.degree)))),
      TableQuery[SemesterTable].forceInsertAll(semesters),
      TableQuery[CourseTable].forceInsertAll(courses),
      TableQuery[RoomTable].forceInsertAll(rooms),
      TableQuery[LabworkTable].forceInsertAll(List(lab, sibling, foreign))
    )

  protected override def beforeEach(): Unit = {
    super.beforeEach()
    runAsyncSequence(
      TableQuery[ReportCardEntryTable].delete,
      TableQuery[ReportCardEvaluationTable].delete,
      TableQuery[ScheduleEntrySupervisorTable].delete,
      TableQuery[ScheduleEntryTable].delete,
      TableQuery[GroupMembershipTable].delete,
      TableQuery[GroupTable].delete,
      TableQuery[TimetableEntrySupervisorTable].delete,
      TableQuery[TimetableEntryTable].delete,
      TableQuery[TimetableBlacklistTable].delete,
      TableQuery[TimetableTable].delete,
      TableQuery[BlacklistTable].delete,
      TableQuery[AssignmentEntryTypeTable].delete,
      TableQuery[AssignmentEntryTable].delete,
      TableQuery[LabworkApplicationFriendTable].delete,
      TableQuery[LabworkApplicationTable].delete
    )
  }

  private def json(raw: RawJson): JsValue = Json.parse(raw.value)

  private def rows(raw: RawJson): List[JsObject] = json(raw).as[List[JsObject]]

  private def personJson(u: UserDb) =
    Json.obj("id" -> u.id, "campusId" -> u.campusId, "lastname" -> u.lastname, "firstname" -> u.firstname)

  private def failing(message: String)(f: => scala.concurrent.Future[Any]): Unit =
    async(f.failed)(_.getMessage shouldBe message)

  private def unknown(f: => scala.concurrent.Future[Any]): Unit = failing(NoEntityFound.getMessage)(f)

  "The schedule of a labwork" should {

    val a    = PlannedGroup("A", students.take(3).map(_.id).toSet)
    val b    = PlannedGroup("B", students.slice(3, 5).map(_.id).toSet)
    val one  = PlannedEntry(day, localTime(8), localTime(9, 30), rooms.head.id, employees.take(2).map(_.id).toSet, a.id)
    val two  = one.copy(start = localTime(10), end = localTime(11), supervisor = Set.empty, group = b.id)
    val plan = SchedulePlan(lab.id, Vector(a, b), Vector(two, one))

    "reject empty plans, duplicate groups and groups without appointments before inserting" in {
      def reject(candidate: SchedulePlan, message: String): Unit = {
        failing(message)(scheduleDao.createSchedule(course.id, candidate))
        runAsync(TableQuery[GroupTable].length.result)(_ shouldBe 0)
      }
      reject(plan.copy(groups = Vector.empty, entries = Vector.empty), "a schedule needs at least one appointment")
      reject(plan.copy(entries = Vector.empty), "a schedule needs at least one appointment")
      reject(plan.copy(groups = Vector(a, b, a)), "group ids must be unique")
      reject(plan.copy(entries = Vector(one)), "groups and appointments do not match")
    }

    "be created with its groups and returned without the labwork" in {
      async(scheduleDao.createSchedule(course.id, plan)) { created =>
        val entries = rows(created)
        entries.map(_ - "id" - "supervisor") shouldBe List(
          Json.obj(
            "date"  -> "2026-03-29",
            "start" -> "08:00:00",
            "end"   -> "09:30:00",
            "room"  -> Json.obj("id" -> rooms.head.id, "label" -> rooms.head.label),
            "group" -> Json.obj("id" -> a.id, "label" -> "A", "size" -> 3)
          ),
          Json.obj(
            "date"  -> "2026-03-29",
            "start" -> "10:00:00",
            "end"   -> "11:00:00",
            "room"  -> Json.obj("id" -> rooms.head.id, "label" -> rooms.head.label),
            "group" -> Json.obj("id" -> b.id, "label" -> "B", "size" -> 2)
          )
        )
        (entries.head \ "supervisor").as[Set[JsObject]] shouldBe employees.take(2).map(personJson).toSet
        (entries.last \ "supervisor").as[JsArray] shouldBe JsArray.empty

        async(scheduleDao.ofLabwork(course.id, lab.id))(_ shouldBe created)
      }
      async(scheduleDao.ofLabwork(otherCourse.id, lab.id))(_.value shouldBe "[]")
      async(groupDao.get(List(labworkFilter(lab.id)), atomic = false))(
        _ should contain theSameElementsAs List(a, b).map(g => Group(g.label, lab.id, g.members, g.id))
      )
    }

    "be created completely or not at all" in {
      val broken = plan.copy(entries = plan.entries :+ one.copy(room = UUID.randomUUID))

      async(scheduleDao.createSchedule(course.id, broken).failed)(_ => ())
      async(groupDao.get(List(labworkFilter(lab.id))))(_ shouldBe empty)
      async(scheduleDao.ofLabwork(course.id, lab.id))(_.value shouldBe "[]")
    }

    "not be created twice or in a labwork of another course" in {
      unknown(scheduleDao.createSchedule(otherCourse.id, plan))
      async(scheduleDao.createSchedule(course.id, plan))(_ => ())
      val again = plan.copy(groups = plan.groups.map(_.copy(id = UUID.randomUUID)), entries = Vector.empty)
      failing("labwork already has groups")(scheduleDao.createSchedule(course.id, again))
    }

    "not attach entries to the groups of another labwork" in {
      val c     = PlannedGroup("C", a.members)
      val other = SchedulePlan(sibling.id, Vector(c), Vector(one.copy(group = c.id)))
      async(scheduleDao.createSchedule(course.id, other))(_ => ())

      val foreign = plan.copy(entries = plan.entries :+ one.copy(group = c.id))
      failing("groups and appointments do not match")(scheduleDao.createSchedule(course.id, foreign))
    }

    "protect assignments and reset the confirmed plan with all card details in one transaction" in {
      val assignment = AssignmentEntryDb(lab.id, 0, "Testat", 1)
      val cards      = app.injector.instanceOf(classOf[ReportCardEntryDao])
      val card       = ReportCardEntryDb(
        students.head.id,
        lab.id,
        "Testat",
        day.sqlDate,
        one.start.sqlTime,
        one.end.sqlTime,
        one.room,
        Set.empty,
        0
      )
      val publication = TableQuery[LabworkTable].filter(_.id === lab.id).map(_.published)
      runAsyncSequence(TableQuery[AssignmentEntryTable] += assignment, publication.update(true))
      async(scheduleDao.createSchedule(course.id, plan))(_ => ())
      val locked = "Der Aufgabenplan ist durch den Staffelplan oder Notenhefte gesperrt."
      failing(locked)(assignmentDao.removeFrom(course.id, assignment.id))
      val untouched = card.copy(labwork = sibling.id, id = UUID.randomUUID)
      runAsyncSequence(
        cards.tableQuery ++= List(card, untouched),
        cards.entryTypeQuery += ReportCardEntryTypeDb(card.id, "Testat"),
        TableQuery[AnnotationTable] += AnnotationDb(card.id, lecturer.id, "note"),
        TableQuery[ReportCardRescheduledTable] += ReportCardRescheduledDb(
          card.id,
          card.date,
          card.start,
          card.end,
          card.room
        )
      )
      failing("Bitte das Löschen der Notenhefte bestätigen.")(scheduleDao.deleteSchedule(course.id, lab.id, false))
      val results = TableQuery[ReportCardEvaluationTable]
      for (explicit <- List(false, true)) {
        runAsyncSequence(results += ReportCardEvaluationDb(card.student, lab.id, passed = false, explicit))
        val evaluated = "Löschen nicht möglich. Es liegen bereits Prüfungsergebnisse vor."
        failing(evaluated)(scheduleDao.deleteSchedule(course.id, lab.id, true))
        runAsyncSequence(results.delete)
      }
      runAsync(publication.result.head)(_ shouldBe true)
      unknown(scheduleDao.deleteSchedule(otherCourse.id, lab.id, true))
      runAsync(cards.tableQuery.length.result)(_ shouldBe 2)
      async(scheduleDao.deleteSchedule(course.id, lab.id, true))(_ shouldBe 2)
      runAsync(publication.result.head)(_ shouldBe false)
      runAsync(cards.tableQuery.map(_.id).result)(_ shouldBe Seq(untouched.id))
      runAsync(cards.entryTypeQuery.length.result)(_ shouldBe 0)
      runAsync(TableQuery[AnnotationTable].length.result)(_ shouldBe 0)
      runAsync(TableQuery[ReportCardRescheduledTable].length.result)(_ shouldBe 0)
      runAsync(TableQuery[AssignmentEntryTable].length.result)(_ shouldBe 1)
      runAsyncSequence(cards.tableQuery += card)
      failing(locked)(assignmentDao.removeFrom(course.id, assignment.id))
      val protocol = AssignmentEntryProtocol(lab.id, "new", Set.empty, 1)
      failing(locked)(assignmentDao.createIn(course.id, protocol))
      failing(locked)(assignmentDao.updateIn(course.id, assignment.id, protocol))
      failing(locked)(assignmentDao.takeover(course.id, sibling.id, lab.id))
    }

    "be deleted with its groups, but only within the course" in {
      val c     = PlannedGroup("C", a.members)
      val other = SchedulePlan(sibling.id, Vector(c), Vector(one.copy(group = c.id)))
      async(scheduleDao.createSchedule(course.id, plan))(_ => ())
      async(scheduleDao.createSchedule(course.id, other))(_ => ())

      val mismatch =
        ScheduleEntryDb(sibling.id, one.start.sqlTime, one.end.sqlTime, day.sqlDate, one.room, Set.empty, a.id)
      async(db.run(scheduleDao.tableQuery += mismatch).failed)(e =>
        e.asInstanceOf[java.sql.SQLException].getSQLState shouldBe "23503"
      )
      async(db.run(TableQuery[RoomTable].filter(_.id === one.room).delete).failed)(e =>
        e.asInstanceOf[java.sql.SQLException].getSQLState shouldBe "23503"
      )
      unknown(scheduleDao.deleteSchedule(otherCourse.id, lab.id, false))
      async(scheduleDao.deleteSchedule(course.id, lab.id, false))(_ shouldBe 2)

      async(scheduleDao.ofLabwork(course.id, lab.id))(_.value shouldBe "[]")
      async(groupDao.get())(_.map(_.id) shouldBe Seq(c.id))
      runAsync(scheduleDao.tableQuery.filter(_.labwork === lab.id).result)(_ shouldBe empty)
      runAsync(groupDao.groupMembershipQuery.map(_.group).distinct.result)(_ shouldBe Seq(c.id))
      runAsync(scheduleDao.scheduleEntrySupervisorQuery.length.result)(_ shouldBe 2)
      async(scheduleDao.deleteSchedule(course.id, lab.id, false))(_ shouldBe 0)
    }
  }

  "The groups of a labwork" should {
    "contain their members" in {
      val people            = students.take(3)
      val List(b, a, other) = List(
        GroupDb("B", lab.id, Set(people(2).id)),
        GroupDb("A", lab.id, people.take(2).map(_.id).toSet),
        GroupDb("D", sibling.id, Set(people.head.id))
      ): @unchecked
      val groups = List(b, a, other)
      runAsyncSequence(
        TableQuery[GroupTable].forceInsertAll(groups),
        TableQuery[GroupMembershipTable].forceInsertAll(groups.flatMap(g => g.members.map(GroupMembership(g.id, _))))
      )

      async(groupDao.ofLabwork(course.id, lab.id)) { result =>
        rows(result).map(_ - "members") shouldBe
          List(Json.obj("id" -> a.id, "label" -> "A"), Json.obj("id" -> b.id, "label" -> "B"))
        rows(result).map(g => (g \ "members").as[Set[JsObject]]) shouldBe
          List(people.take(2).map(personJson).toSet, Set(personJson(people(2))))
      }
      async(groupDao.ofLabwork(otherCourse.id, lab.id))(_.value shouldBe "[]")
      runAsync(groupDao.members(lab.id))(
        _ shouldBe List("A", "A", "B").zip(people).map {
          case (label, u) => GroupMember(label, u.campusId, u.lastname, u.firstname, u.email)
        }
      )
    }
  }

  "The timetable of a labwork" should {
    val global    = BlacklistDb("global", day.sqlDate, localTime(0).sqlTime, localTime(23, 59).sqlTime, global = true)
    val local     = global.copy(label = "local", date = day.plusDays(1).sqlDate, global = false, id = UUID.randomUUID)
    val slot      = TimetableEntry(employees.take(2).map(_.id).toSet, rooms.head.id, 1, localTime(8), localTime(9))
    val late      = slot.copy(supervisor = Set.empty, dayIndex = 2)
    val timetable = TimetableDb(lab.id, Set(slot, late), day.sqlDate, Set(global.id, local.id))

    def blacklists(raw: RawJson) = (json(raw) \ "localBlacklist" \\ "label").map(_.as[String])

    def create(): Unit = {
      runAsyncSequence(TableQuery[BlacklistTable].forceInsertAll(List(global, local)))
      async(timetableDao.createIn(course.id, timetable))(_ => ())
    }

    "contain slots, supervisors and blacklists" in {
      async(timetableDao.ofLabwork(course.id, lab.id))(_.value shouldBe "null")
      create()

      async(timetableDao.ofLabwork(course.id, lab.id)) { raw =>
        val result = json(raw)
        (result \ "id").as[UUID] shouldBe timetable.id
        (result \ "start").as[String] shouldBe "2026-03-29"
        (result \ "labwork").as[JsObject] shouldBe Json.obj("id" -> lab.id, "course" -> course.id)
        val entries = (result \ "entries").as[List[JsObject]]
        entries.map(_ - "supervisor") shouldBe List(1, 2).map(day =>
          Json.obj(
            "dayIndex" -> day,
            "start"    -> "08:00:00",
            "end"      -> "09:00:00",
            "room"     -> Json.obj("id" -> rooms.head.id, "label" -> rooms.head.label)
          )
        )
        entries.map(e => (e \ "supervisor").as[Set[JsObject]]) shouldBe
          List(employees.take(2).map(personJson).toSet, Set.empty)
        (result \ "localBlacklist").as[List[JsObject]].head shouldBe Json.obj(
          "id"     -> global.id,
          "label"  -> "global",
          "global" -> true,
          "date"   -> "2026-03-29",
          "start"  -> "00:00:00",
          "end"    -> "23:59:00"
        )
        blacklists(raw) shouldBe Seq("global", "local")
      }
      async(timetableDao.ofLabwork(otherCourse.id, lab.id))(_.value shouldBe "null")
    }

    "reject multiple valid timetables even if only one has entries" in {
      create()
      val extra = timetable.copy(id = UUID.randomUUID)
      runAsyncSequence(TableQuery[TimetableTable].forceInsert(extra))
      failing("more than one timetable found")(timetableDao.planOf(lab.id))
      async(timetableDao.delete(extra.id))(_ => ())
      async(timetableDao.planOf(lab.id))(_.entries should contain theSameElementsAs Vector(slot, late))
    }

    "be the input of a schedule" in {
      failing("timetable entries must be set")(timetableDao.planOf(lab.id))
      create()
      async(timetableDao.planOf(lab.id)) { plan =>
        plan.start shouldBe day
        plan.entries should contain theSameElementsAs Vector(slot, late)
        plan.blocked should contain theSameElementsAs
          List(day, day.plusDays(1)).map(Interval(_, localTime(0), localTime(23, 59)))
      }
    }

    "be changed only within the course" in {
      create()
      unknown(timetableDao.updateIn(otherCourse.id, timetable.copy(entries = Set.empty)))
      unknown(timetableDao.removeBlacklist(otherCourse.id, timetable.id, local.id))
      async(timetableDao.updateIn(course.id, timetable.copy(entries = Set(late))))(raw =>
        (json(raw) \ "entries" \\ "dayIndex").map(_.as[Int]) shouldBe Seq(2)
      )
    }

    "explain that a blacklist was deleted while the page was open" in {
      create()
      runAsyncSequence(TableQuery[BlacklistTable].filter(_.id === global.id).delete)
      val gone = "Eine Blacklist des Rahmenplans wurde inzwischen gelöscht. Bitte die Seite neu laden."
      failing(gone)(timetableDao.updateIn(course.id, timetable.copy(entries = Set(late))))
      failing(gone)(timetableDao.createIn(otherCourse.id, timetable.copy(labwork = foreign.id, id = UUID.randomUUID)))
      async(timetableDao.ofLabwork(course.id, lab.id)) { raw =>
        blacklists(raw) shouldBe Seq("local")
        (json(raw) \ "entries").as[JsArray].value should have size 2
      }
      async(timetableDao.updateIn(course.id, timetable.copy(localBlacklist = Set(local.id))))(
        blacklists(_) shouldBe Seq("local")
      )
    }

    "leave a local blacklist intact while another course still uses it" in {
      create()
      val other = timetable.copy(labwork = foreign.id, id = UUID.randomUUID)
      async(timetableDao.createIn(otherCourse.id, other))(_ => ())
      async(timetableDao.removeBlacklist(course.id, timetable.id, local.id))(blacklists(_) shouldBe Seq("global"))
      runAsync(TableQuery[BlacklistTable].filter(b => b.id === local.id).exists.result)(_ shouldBe true)
    }

    "delete a shared local blacklist when the last two timetables release it concurrently" in {
      create()
      val other = timetable.copy(labwork = foreign.id, id = UUID.randomUUID)
      async(timetableDao.createIn(otherCourse.id, other))(_ => ())
      val first  = timetableDao.removeBlacklist(course.id, timetable.id, local.id)
      val second = timetableDao.removeBlacklist(otherCourse.id, other.id, local.id)
      async(first.zip(second))(_ => ())
      runAsync(TableQuery[BlacklistTable].map(_.id).result)(_ shouldBe Seq(global.id))
    }

    "lose a blacklist, which is deleted unless it is global" in {
      create()
      async(timetableDao.removeBlacklist(course.id, timetable.id, global.id))(blacklists(_) shouldBe Seq("local"))
      async(timetableDao.removeBlacklist(course.id, timetable.id, local.id))(blacklists(_) shouldBe empty)
      runAsync(TableQuery[BlacklistTable].map(_.id).result)(_ shouldBe Seq(global.id))
      failing("blacklist is not a local blacklist of the timetable")(
        timetableDao.removeBlacklist(course.id, timetable.id, global.id)
      )
    }

    "get local blacklists that are unique per day within the timetable only" in {
      create()
      val other = timetable.copy(labwork = foreign.id, localBlacklist = Set.empty, id = UUID.randomUUID)
      async(timetableDao.createIn(otherCourse.id, other))(_ => ())
      val exam  = BlacklistDb("exam", day.sqlDate, localTime(10).sqlTime, localTime(12).sqlTime, global = false)
      val again = exam.copy(id = UUID.randomUUID)

      async(timetableDao.addBlacklist(course.id, timetable.id, exam))(
        blacklists(_) shouldBe Seq("global", "exam", "local")
      )
      async(timetableDao.addBlacklist(otherCourse.id, other.id, again))(blacklists(_) shouldBe Seq("exam"))
      failing("the timetable already blocks this label or slot")(
        timetableDao.addBlacklist(course.id, timetable.id, again.copy(id = UUID.randomUUID))
      )
      failing("the timetable already blocks this label or slot")(
        timetableDao.addBlacklist(course.id, timetable.id, again.copy(label = "other", id = UUID.randomUUID))
      )
      failing("only local blacklists can be added to a timetable")(
        timetableDao.addBlacklist(course.id, timetable.id, again.copy(label = "x", global = true))
      )
      unknown(timetableDao.addBlacklist(otherCourse.id, timetable.id, again.copy(label = "x")))
      runAsync(TableQuery[BlacklistTable].filter(_.label === "exam").length.result)(_ shouldBe 2)
    }

    "change its own local blacklists only" in {
      create()
      val moved = local.copy(label = "moved", start = localTime(8).sqlTime, end = localTime(9).sqlTime)

      async(timetableDao.updateBlacklist(course.id, timetable.id, moved)) { raw =>
        (json(raw) \\ "label").map(_.as[String]) should contain("moved")
        (json(raw) \\ "start").map(_.as[String]) should contain("08:00:00")
      }
      failing("the timetable already blocks this label or slot")(
        timetableDao.updateBlacklist(course.id, timetable.id, moved.copy(label = "global", date = day.sqlDate))
      )
      failing("blacklist is not a local blacklist of the timetable")(
        timetableDao.updateBlacklist(course.id, timetable.id, global.copy(label = "x", global = false))
      )
      unknown(timetableDao.updateBlacklist(otherCourse.id, timetable.id, moved.copy(label = "x")))

      val other = timetable.copy(labwork = foreign.id, localBlacklist = Set(local.id), id = UUID.randomUUID)
      async(timetableDao.createIn(otherCourse.id, other))(_ => ())
      failing("blacklist is also used by another course")(
        timetableDao.updateBlacklist(course.id, timetable.id, moved.copy(label = "again"))
      )
      runAsync(TableQuery[BlacklistTable].filter(_.id === local.id).map(_.label).result)(_ shouldBe Seq("moved"))
    }

    "be saved while others remove its blacklists" in {
      val days       = (0 until 40).toList
      val holidays   = days.map(i => BlacklistDb.entireDay(s"holiday $i", day.plusDays(i), global = true))
      val everything = timetable.copy(localBlacklist = holidays.map(_.id).toSet)

      runAsyncSequence(TableQuery[BlacklistTable].forceInsertAll(holidays))
      async(timetableDao.createIn(course.id, everything))(_ => ())

      val saves    = days.map(_ => timetableDao.updateIn(course.id, everything))
      val removals = holidays.map(h => timetableDao.removeBlacklist(course.id, timetable.id, h.id))
      async(Future.sequence(saves ++ removals))(_ should have size 80)
    }
  }

  "The assignments of a labwork" should {
    def protocol(label: String, duration: Int = 1) =
      AssignmentEntryProtocol(lab.id, label, Set(AssignmentEntryType.Attendance), duration)

    def create(labels: String*): Unit =
      labels.foreach(l => async(assignmentDao.createIn(course.id, protocol(l)))(_ => ()))

    def assignments(labwork: UUID = lab.id): List[(Int, String)] = {
      var result = List.empty[(Int, String)]
      async(assignmentDao.ofLabwork(course.id, labwork)) { raw =>
        result = rows(raw).map(r => ((r \ "index").as[Int], (r \ "label").as[String]))
      }
      result
    }

    def idOf(label: String): UUID = {
      var result = UUID.randomUUID
      async(assignmentDao.ofLabwork(course.id, lab.id)) { raw =>
        result = rows(raw).find(r => (r \ "label").as[String] == label).map(r => (r \ "id").as[UUID]).get
      }
      result
    }

    "be appended and updated in place" in {
      create("a", "b")
      async(assignmentDao.updateIn(course.id, idOf("b"), protocol("c", duration = 3))) { raw =>
        json(raw).as[JsObject] - "id" shouldBe Json.obj(
          "index"    -> 1,
          "label"    -> "c",
          "duration" -> 3,
          "types"    -> Json.arr(Json.obj("entryType" -> AssignmentEntryType.Attendance.entryType))
        )
      }
      assignments() shouldBe List(0 -> "a", 1 -> "c")
      async(assignmentDao.durations(lab.id))(_ shouldBe Vector(1, 3))
      async(assignmentDao.ofLabwork(otherCourse.id, lab.id))(_.value shouldBe "[]")
    }

    "close the gap of a removed assignment" in {
      create("a", "b", "c", "d")
      async(assignmentDao.removeFrom(course.id, idOf("b")))(_ => ())
      assignments() shouldBe List(0 -> "a", 1 -> "c", 2 -> "d")
      create("e")
      assignments().last shouldBe (3 -> "e")
    }

    "be reported as unknown if someone else removes it at the same moment" in {
      create("a", "b")
      val id      = idOf("a")
      val removal = LabworkScope.lock(course.id, lab.id).andThen(assignmentDao.rows.filter(_.id === id).delete)
      unknown(afterLock(removal)(assignmentDao.removeFrom(course.id, id)))
      assignments().map(_._2) shouldBe List("b")
    }

    "be changed only within the course" in {
      create("a")
      val id = idOf("a")
      unknown(assignmentDao.createIn(otherCourse.id, protocol("b")))
      unknown(assignmentDao.updateIn(otherCourse.id, id, protocol("b")))
      unknown(assignmentDao.updateIn(course.id, id, protocol("b").copy(labwork = sibling.id)))
      unknown(assignmentDao.removeFrom(otherCourse.id, id))
      unknown(assignmentDao.takeover(course.id, lab.id, foreign.id))
      assignments() shouldBe List(0 -> "a")
    }

    "be taken over with their types into a labwork without assignments" in {
      failing("source labwork has no assignment entries")(assignmentDao.takeover(course.id, lab.id, sibling.id))
      create("a", "b")
      async(assignmentDao.takeover(course.id, lab.id, sibling.id)) { raw =>
        rows(raw).map(_ - "id") shouldBe List("a", "b").zipWithIndex.map {
          case (label, index) =>
            Json.obj(
              "index"    -> index,
              "label"    -> label,
              "duration" -> 1,
              "types"    -> Json.arr(Json.obj("entryType" -> AssignmentEntryType.Attendance.entryType))
            )
        }
      }
      assignments() shouldBe List(0 -> "a", 1 -> "b")
      failing("labwork already has assignment entries")(assignmentDao.takeover(course.id, lab.id, sibling.id))
    }
  }

  "The applications of a labwork" should {
    val List(anna, ben, carl) = students.take(3): @unchecked
    val application           = LabworkApplicationDb(lab.id, anna.id, Set(ben.id, carl.id))

    "be written by the applicant and return what the pages need" in {
      async(applicationDao.submit(application, course = None)) { raw =>
        val result = json(raw).as[JsObject]
        result - "friends" - "lastModified" shouldBe Json.obj(
          "id"        -> application.id,
          "labwork"   -> Json.obj("id" -> lab.id),
          "applicant" -> personJson(anna)
        )
        (result \ "friends").as[Set[JsObject]] shouldBe
          Set(ben, carl).map(u => Json.obj("id" -> u.id, "campusId" -> u.campusId))

        async(applicationDao.ofLabwork(course.id, lab.id))(list =>
          rows(list).map(r => r - "friends") shouldBe List(result - "labwork" - "friends")
        )
      }
      async(applicationDao.ofLabwork(otherCourse.id, lab.id))(_.value shouldBe "[]")
      async(applicationDao.preferences(lab.id))(_ shouldBe Vector(anna.id -> Set(ben.id, carl.id)))
      runAsync(applicationDao.applicants(lab.id))(
        _.map(_.copy(lastModified = null)) shouldBe
          Seq(Applicant(anna.campusId, anna.lastname, anna.firstname, null))
      )
      async(applicationDao.submit(application.copy(id = UUID.randomUUID), None).failed)(
        _ shouldBe a[ModelAlreadyExists[?]]
      )
    }

    "keep the applicant and the labwork" in {
      async(applicationDao.submit(application, None))(_ => ())
      val stolen = application.copy(applicant = ben.id, friends = Set.empty)

      async(applicationDao.revise(stolen, None).failed)(_ shouldBe a[ModelAlreadyExists[?]])
      async(applicationDao.revise(application.copy(labwork = sibling.id), None).failed)(
        _ shouldBe a[ModelAlreadyExists[?]]
      )
      async(applicationDao.preferences(lab.id))(_ shouldBe Vector(anna.id -> Set(ben.id, carl.id)))

      async(applicationDao.revise(application.copy(friends = Set(ben.id)), Some(course.id)))(_ => ())
      async(applicationDao.preferences(lab.id))(_ shouldBe Vector(anna.id -> Set(ben.id)))
    }

    "be changed by course members only within the course" in {
      unknown(applicationDao.submit(application, Some(otherCourse.id)))
      async(applicationDao.submit(application, Some(course.id)))(_ => ())
      unknown(applicationDao.revise(application, Some(otherCourse.id)))
    }
  }

  "The header of a labwork" should {
    "name the labwork only within its course" in {
      runAsync(LabworkScope.header(course.id, lab.id))(
        _ shouldBe LabworkHeader(
          "lab",
          semesters.head.abbreviation,
          course.label,
          s"${lecturer.firstname} ${lecturer.lastname}",
          degrees.head.label
        )
      )
      unknown(db.run(LabworkScope.header(otherCourse.id, lab.id)))
    }
  }

  private implicit def ctx: scala.concurrent.ExecutionContext = scala.concurrent.ExecutionContext.global
}
