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

  private implicit val applicationWrites: Writes[LabworkApplication] = Json.writes[LabworkApplication]
  private implicit val cardWrites: Writes[ReportCardEntry]           = Json.writes[ReportCardEntry]
  private implicit val scheduleWrites: Writes[ScheduleEntry]         = Json.writes[ScheduleEntry]
  private implicit val groupWrites: Writes[Group]                    = Json.writes[Group]
  private implicit val slotWrites: Writes[TimetableEntry]            = Json.writes[TimetableEntry]
  private implicit val timetableWrites: Writes[Timetable]            = Json.writes[Timetable]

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
      TableQuery[ReportCardEntryTypeTable] ++= cards.flatMap(_.entryTypes),
      TableQuery[ReportCardEvaluationTable] += evaluation
    )

  protected override def afterAll(): Unit =
    try FileUtils.deleteDirectory(destFolder)
    finally super.afterAll()

  private def insertTimetableEntries() = {
    import utils.date.DateTimeOps.LocalTimeConverter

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

      async(service.backup(destFolder, shouldOverride = true)) { files =>
        val actual   = files.map(f => f.getName -> read(f)).toMap
        val expected = Map(
          "User.json"               -> json((lecturer :: employees ++ students).map(_.toUniqueEntity)),
          "Course.json"             -> json(courses.map(_.toUniqueEntity: CourseLike)),
          "Degree.json"             -> json(fallback :: degrees.map(_.toUniqueEntity)),
          "LabworkApplication.json" -> json(labworkApplications.map(_.toUniqueEntity)),
          "Labwork.json"            -> json(
            labworks.map(l => Json.toJson(l.toUniqueEntity).as[JsObject] + ("evaluationRules" -> Json.arr()))
          ),
          "Role.json"                 -> json(roles.map(_.toUniqueEntity)),
          "Room.json"                 -> json((special :: rooms).map(_.toUniqueEntity)),
          "Semester.json"             -> json(semesters.map(_.toUniqueEntity)),
          "Timetable.json"            -> json(timetables.map(_.toUniqueEntity)),
          "Blacklist.json"            -> json(blacklists.map(_.toUniqueEntity)),
          "ReportCardEntry.json"      -> json(cards.map(_.toUniqueEntity)),
          "Authority.json"            -> json((courseAuthority :: authorities).map(_.toUniqueEntity)),
          "ScheduleEntry.json"        -> json(scheduleEntries.map(_.toUniqueEntity)),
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

    "use distinct file names unless files should be overridden" in {
      async(service.backup(new File(destFolder, "distinct"), shouldOverride = false)) {
        _.map(_.getName).filter(_.endsWith("Degree.json")).head should fullyMatch regex "-?\\d+_Degree\\.json"
      }
    }

    "leave no incomplete backup behind" in {
      val folder = new File(destFolder, "failing")

      runAsyncSequence(sqlu"""alter table "GROUP" rename to "GROUP_"""")
      try async(service.backup(folder, shouldOverride = false).failed)(_.getMessage should include("GROUP"))
      finally runAsyncSequence(sqlu"""alter table "GROUP_" rename to "GROUP"""")

      folder.list() shouldBe empty
    }
  }
}
