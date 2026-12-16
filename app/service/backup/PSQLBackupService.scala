package service.backup

import java.io.File
import java.nio.file.Files
import java.sql.Connection
import java.time.format.DateTimeFormatter
import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.Future
import scala.util.control.NonFatal
import scala.util.Using

import org.apache.commons.io.FileUtils
import slick.jdbc.PostgresProfile.api._
import slick.jdbc.TransactionIsolation

/**
 * PostgreSQL serialises the rows and the JVM only copies them to the files, so the memory needed does not depend on the
 * size of the database. All files show the same snapshot.
 */
@Singleton
final class PSQLBackupService @Inject() (private val db: Database) extends BackupService {

  import PSQLBackupService._

  override def backup(rootFolder: File, shouldOverride: Boolean): Future[Vector[File]] = {
    val timestamp = LocalDateTime.now.format(DateTimeFormatter.ofPattern("yyyy-MM-dd-HH:mm:ss"))
    val folder    = new File(rootFolder, s"Backup_$timestamp")

    def file(name: String) =
      new File(folder, if (shouldOverride) s"$name.json" else s"${UUID.randomUUID.hashCode}_$name.json")

    val writeAll = SimpleDBIO { context =>
      try {
        Files.createDirectories(folder.toPath)
        entities.flatMap { case (name, query) => write(context.connection, query, file(name)) }
      } catch {
        case NonFatal(e) =>
          FileUtils.deleteQuietly(folder) // an incomplete backup must not look like a complete one
          throw e
      }
    }

    db.run(writeAll.transactionally.withTransactionIsolation(TransactionIsolation.RepeatableRead))
  }

  /** Writes a JSON array, or no file if there are no rows. Needs a transaction, otherwise the driver loads all rows. */
  private def write(connection: Connection, query: String, file: File): Option[File] =
    Using.resource(connection.createStatement()) { statement =>
      statement.setFetchSize(1000)
      val result = statement.executeQuery(query)

      Option.when(result.next()) {
        Using.resource(Files.newBufferedWriter(file.toPath)) { writer =>
          writer.write("[")
          writer.write(result.getString(1))
          while (result.next()) {
            writer.write(",")
            writer.write(result.getString(1))
          }
          writer.write("]")
        }
        file
      }
    }
}

object PSQLBackupService {

  private def date(table: String, column: String) = s"""to_char($table."$column", 'YYYY-MM-DD')"""

  private def time(table: String, column: String) = s"""to_char($table."$column", 'HH24:MI:SS')"""

  private def lastModified(table: String) = s"""to_char($table."LAST_MODIFIED", 'YYYY-MM-DD"T"HH24:MI')"""

  /** One JSON object per row. The column names are the keys. */
  private def objects(query: String) = s"select row_to_json(entity)::text from ($query) entity"

  private def objectsWithoutNulls(query: String) =
    s"select json_strip_nulls(row_to_json(entity))::text from ($query) entity"

  /** File names and queries. Invalidated entities are included, except for report cards. */
  private val entities: Vector[(String, String)] = Vector(
    "User" -> objectsWithoutNulls("""
      select "SYSTEM_ID" "systemId", "CAMPUS_ID" "campusId", "LASTNAME" "lastname", "FIRSTNAME" "firstname",
        "EMAIL" "email", "REGISTRATION_ID" "registrationId", "ENROLLMENT" "enrollment", "ID" "id"
      from "USERS"
    """),
    "AssignmentEntry" -> objects("""
      select e."LABWORK" "labwork", e."INDEX" "index", e."LABEL" "label", array(
          select json_build_object('entryType', t."ENTRY_TYPE")
          from "ASSIGNMENT_ENTRY_TYPE" t where t."ASSIGNMENT_ENTRY" = e."ID"
        ) "types", e."DURATION" "duration", e."ID" "id"
      from "ASSIGNMENT_ENTRY" e
    """),
    "Course" -> objects("""
      select "LABEL" "label", "DESCRIPTION" "description", "ABBREVIATION" "abbreviation", "LECTURER" "lecturer",
        "SEMESTER_INDEX" "semesterIndex", "ID" "id"
      from "COURSES"
    """),
    "Degree" -> objects("""
      select "LABEL" "label", "ABBREVIATION" "abbreviation", "ID" "id" from "DEGREES"
    """),
    "LabworkApplication" -> objects(s"""
      select a."LABWORK" "labwork", a."APPLICANT" "applicant", array(
          select f."FRIEND" from "LABWORKAPPLICATION_FRIEND" f where f."LABWORKAPPLICATION" = a."ID"
        ) "friends", ${lastModified("a")} "lastModified", a."ID" "id"
      from "LABWORKAPPLICATIONS" a
    """),
    "Labwork" -> objects("""
      select "LABEL" "label", "DESCRIPTION" "description", "SEMESTER" "semester", "COURSE" "course",
        "DEGREE" "degree", "SUBSCRIBABLE" "subscribable", "PUBLISHED" "published", "ID" "id"
      from "LABWORK"
    """),
    "Role" -> objects("""
      select "LABEL" "label", "ID" "id" from "ROLES"
    """),
    "Room" -> objects("""
      select "LABEL" "label", "DESCRIPTION" "description", "CAPACITY" "capacity", "ID" "id" from "ROOMS"
    """),
    "Semester" -> objects(s"""
      select s."LABEL" "label", s."ABBREVIATION" "abbreviation", ${date("s", "START")} "start",
        ${date("s", "END")} "end", ${date("s", "EXAM_START")} "examStart", s."ID" "id"
      from "SEMESTERS" s
    """),
    "Timetable" -> objects(s"""
      select t."LABWORK" "labwork", array(
          select json_build_object(
            'supervisor', array(
              select s."SUPERVISOR" from "TIMETABLE_ENTRY_SUPERVISOR" s where s."TIMETABLE_ENTRY" = e."ID"
            ),
            'room', e."ROOM",
            'dayIndex', e."DAY_INDEX",
            'start', ${time("e", "START")},
            'end', ${time("e", "END")}
          )
          from "TIMETABLE_ENTRY" e where e."TIMETABLE" = t."ID"
        ) "entries", ${date("t", "START")} "start", array(
          select b."BLACKLIST" from "TIMETABLE_BLACKLIST" b where b."TIMETABLE" = t."ID"
        ) "localBlacklist", t."ID" "id"
      from "TIMETABLE" t
    """),
    "Blacklist" -> objects(s"""
      select b."LABEL" "label", ${date("b", "DATE")} "date", ${time("b", "START")} "start",
        ${time("b", "END")} "end", b."GLOBAL" "global", b."ID" "id"
      from "BLACKLIST" b
    """),
    "ReportCardEntry" -> objects(s"""
      select r."STUDENT" "student", r."LABWORK" "labwork", r."LABEL" "label", ${date("r", "DATE")} "date",
        ${time("r", "START")} "start", ${time("r", "END")} "end", r."ROOM" "room", array(
          select json_build_object('entryType', t."ENTRY_TYPE", 'bool', t."BOOL", 'int', t."INT", 'id', t."ID")
          from "REPORT_CARD_ENTRY_TYPE" t where t."REPORT_CARD_ENTRY" = r."ID"
        ) "entryTypes", r."ASSIGNMENT_INDEX" "assignmentIndex", r."ID" "id"
      from "REPORT_CARD_ENTRY" r where r."INVALIDATED" is null
    """),
    "Authority" -> objectsWithoutNulls("""
      select "USER" "user", "ROLE" "role", "COURSE" "course", "ID" "id" from "AUTHORITIES"
    """),
    "ScheduleEntry" -> objects(s"""
      select s."LABWORK" "labwork", ${time("s", "START")} "start", ${time("s", "END")} "end",
        ${date("s", "DATE")} "date", s."ROOM" "room", array(
          select v."SUPERVISOR" from "SCHEDULE_ENTRY_SUPERVISOR" v where v."SCHEDULE_ENTRY" = s."ID"
        ) "supervisor", s."GROUP" "group", s."ID" "id"
      from "SCHEDULE_ENTRY" s
    """),
    "Group" -> objects("""
      select g."LABEL" "label", g."LABWORK" "labwork", array(
          select m."STUDENT" from "GROUP_MEMBERSHIP" m where m."GROUP" = g."ID"
        ) "members", g."ID" "id"
      from "GROUP" g
    """),
    "ReportCardEvaluation" -> objects(s"""
      select e."STUDENT" "student", e."LABWORK" "labwork", e."LABEL" "label", e."BOOL" "bool", e."INT" "int",
        ${lastModified("e")} "lastModified", e."ID" "id"
      from "REPORT_CARD_EVALUATION" e
    """)
  )
}
