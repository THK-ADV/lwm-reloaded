package service

import java.io.File
import java.nio.file.Files
import java.util.UUID

import base.PostgresDbSpec
import dao._
import database._
import models._
import org.apache.commons.io.FileUtils
import play.api.libs.json._
import service.backup.BackupService

final class BackupServiceSpec extends PostgresDbSpec {

  import AbstractDaoSpec._
  import profile.api._
  import utils.date.DateTimeJsonFormatter._
  import utils.date.DateTimeOps._

  private implicit val groupWrites: Writes[Group]         = Json.writes[Group]
  private implicit val slotWrites: Writes[TimetableEntry] = Json.writes[TimetableEntry]

  private val service    = app.injector.instanceOf(classOf[BackupService])
  private val destFolder = Files.createTempDirectory("lwm-backup-test-").toFile

  private val special  = RoomDb("\"quoted\" \\ back\nslash ü €", "", 1)
  private val lecturer = employees.head.copy(
    campusId = UserDb.MissingCampusId,
    status = database.helper.UserStatus.LecturerStatus,
    id = UUID.randomUUID
  )
  private val courseAuthority = AuthorityDb(employees.head.id, roles.head.id, Some(courses.head.id))
  private val cards           = reportCardEntries.take(1500) // more than the driver fetches at once
  private val types           = reportCardEntryTypes.filter(t => cards.exists(_.id == t.reportCardEntry))
  private val evaluation      = ReportCardEvaluationDb(
    students.head.id,
    labworks.head.id,
    passed = true,
    explicit = true,
    java.sql.Timestamp.valueOf("2026-02-01 10:30:00")
  )

  protected override def dependencies =
    DBIO.seq(
      TableQuery[DegreeTable] ++= degrees,
      TableQuery[UserTable] ++= lecturer :: employees ++ students,
      TableQuery[SemesterTable] ++= semesters,
      TableQuery[CourseTable] ++= courses,
      TableQuery[LabworkTable] ++= labworks,
      TableQuery[RoomTable] ++= special :: rooms,
      TableQuery[RoleTable] ++= roles,
      TableQuery[AuthorityTable] ++= courseAuthority :: authorities,
      TableQuery[BlacklistTable] ++= blacklists,
      TableQuery[TimetableTable] ++= timetables,
      TableQuery[TimetableBlacklistTable] ++= timetables.flatMap(t =>
        t.localBlacklist.map(b => TimetableBlacklist(t.id, b))
      ),
      TableQuery[LabworkApplicationTable] ++= labworkApplications,
      TableQuery[LabworkApplicationFriendTable] ++= labworkApplications.flatMap(a =>
        a.friends.map(f => LabworkApplicationFriend(a.id, f))
      ),
      TableQuery[GroupTable] ++= groups,
      TableQuery[GroupMembershipTable] ++= groupMemberships,
      TableQuery[ScheduleEntryTable] ++= scheduleEntries,
      TableQuery[ScheduleEntrySupervisorTable] ++= scheduleEntries.flatMap(s =>
        s.supervisor.map(u => ScheduleEntrySupervisor(s.id, u))
      ),
      TableQuery[ReportCardEntryTable] ++= cards,
      TableQuery[ReportCardEntryTypeTable] ++= types,
      TableQuery[ReportCardEvaluationTable] += evaluation
    )

  protected override def afterAll(): Unit =
    try FileUtils.deleteDirectory(destFolder)
    finally super.afterAll()

  private def insertTimetableEntries() = {
    val entries = timetables.flatMap(t =>
      t.entries.map(e => TimetableEntryDb(t.id, e.room, e.supervisor, e.dayIndex, e.start.sqlTime, e.end.sqlTime))
    )
    runAsyncSequence(
      TableQuery[TimetableEntryTable] ++= entries,
      TableQuery[TimetableEntrySupervisorTable] ++= entries.flatMap(e =>
        e.supervisor.map(TimetableEntrySupervisor(e.id, _))
      )
    )
  }

  /** The order of rows and of sets is not part of the format. */
  private def sorted(json: JsValue): JsValue =
    json match {
      case JsArray(values)  => JsArray(values.map(sorted).sortBy(_.toString))
      case JsObject(fields) => JsObject(fields.view.mapValues(sorted).toMap.toSeq.sortBy(_._1))
      case other            => other
    }

  private def read(file: File): JsValue = sorted(Json.parse(Files.readAllBytes(file.toPath)))

  private def json[A](entities: Seq[A])(implicit writes: Writes[A]): JsValue = sorted(Json.toJson(entities))

  "A BackupService" should {

    "write every kind of entity in the format of the API" in {
      insertTimetableEntries()
      val fallbackId = db.run(TableQuery[DegreeTable].filter(_.label === "Sonstiges").map(_.id).result.head).futureValue
      val fallback   = Degree("Sonstiges", "Sonstiges", fallbackId)

      async(service.backup(destFolder)) { files =>
        val actual   = files.map(f => f.getName -> read(f)).toMap
        val expected = Map(
          "User.json"               -> json((lecturer :: employees ++ students).map(_.toUniqueEntity)),
          "Course.json"             -> json(courses.map(_.toUniqueEntity: CourseLike)),
          "Degree.json"             -> json(fallback :: degrees.map(_.toUniqueEntity)),
          "LabworkApplication.json" -> json(
            labworkApplications.map(a =>
              Json.obj(
                "labwork"      -> a.labwork,
                "applicant"    -> a.applicant,
                "friends"      -> a.friends,
                "lastModified" -> a.lastModified.dateTime,
                "id"           -> a.id
              )
            )
          ),
          "Labwork.json" -> json(
            labworks.map(l =>
              Json.obj(
                "label"           -> l.label,
                "description"     -> l.description,
                "semester"        -> l.semester,
                "course"          -> l.course,
                "degree"          -> l.degree,
                "subscribable"    -> l.subscribable,
                "published"       -> l.published,
                "evaluationRules" -> Json.arr(),
                "id"              -> l.id
              )
            )
          ),
          "Role.json"      -> json(roles.map(_.toUniqueEntity)),
          "Room.json"      -> json((special :: rooms).map(_.toUniqueEntity)),
          "Semester.json"  -> json(semesters.map(_.toUniqueEntity)),
          "Timetable.json" -> json(
            timetables.map(t =>
              Json.obj(
                "labwork"        -> t.labwork,
                "entries"        -> t.entries,
                "start"          -> t.start.localDate,
                "localBlacklist" -> t.localBlacklist,
                "id"             -> t.id
              )
            )
          ),
          "Blacklist.json"       -> json(blacklists.map(_.toUniqueEntity)),
          "ReportCardEntry.json" -> json(cards.map { c =>
            Json.obj(
              "student"    -> c.student,
              "labwork"    -> c.labwork,
              "label"      -> c.label,
              "date"       -> c.date.toString,
              "start"      -> c.start.toString,
              "end"        -> c.end.toString,
              "room"       -> c.room,
              "entryTypes" -> types
                .filter(_.reportCardEntry == c.id)
                .map(t => ReportCardEntryType(t.entryType, t.bool, t.int, t.id)),
              "assignmentIndex" -> c.assignmentIndex,
              "id"              -> c.id
            )
          }),
          "Authority.json"     -> json((courseAuthority :: authorities).map(_.toUniqueEntity)),
          "ScheduleEntry.json" -> json(
            scheduleEntries.map(s =>
              Json.obj(
                "labwork"    -> s.labwork,
                "start"      -> s.start.localTime,
                "end"        -> s.end.localTime,
                "date"       -> s.date.localDate,
                "room"       -> s.room,
                "supervisor" -> s.supervisor,
                "group"      -> s.group,
                "id"         -> s.id
              )
            )
          ),
          "Group.json"                -> json(groups.map(_.toUniqueEntity)),
          "ReportCardEvaluation.json" -> Json.arr(
            Json.obj(
              "explicit"     -> true,
              "labwork"      -> evaluation.labwork,
              "lastModified" -> "2026-02-01T10:30",
              "passed"       -> true,
              "student"      -> evaluation.student
            )
          )
        )

        // there are no assignment entries, so they have no file
        actual.keySet shouldBe expected.keySet
        expected.foreach { case (name, content) => withClue(name)(actual(name) == content shouldBe true) }
      }
    }

    "leave no incomplete backup behind" in {
      val folder = new File(destFolder, "failing")

      runAsyncSequence(sqlu"""alter table "GROUP" rename to "GROUP_"""")
      try async(service.backup(folder).failed)(_.getMessage should include("GROUP"))
      finally runAsyncSequence(sqlu"""alter table "GROUP_" rename to "GROUP"""")

      folder.list() shouldBe empty
    }
  }
}
