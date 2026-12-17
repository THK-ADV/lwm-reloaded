package models

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import play.api.libs.json._
import utils.date.DateTimeJsonFormatter._

case class ReportCardEntry(
    student: UUID,
    labwork: UUID,
    label: String,
    date: LocalDate,
    start: LocalTime,
    end: LocalTime,
    room: UUID,
    entryTypes: Set[ReportCardEntryType],
    assignmentIndex: Int,
    id: UUID = UUID.randomUUID
) extends UniqueEntity

/** An entry to append to the report cards of a labwork. */
case class ReportCardEntryDescription(
    label: String,
    date: LocalDate,
    start: LocalTime,
    end: LocalTime,
    room: UUID,
    entryTypes: Set[String]
)

/** What a student has achieved in a labwork. */
case class ReportCardSummary(
    systemId: String,
    lastname: String,
    firstname: String,
    registrationId: String,
    attendances: Int,
    certificates: Int,
    bonus: Int
)

object ReportCardEntryDescription {
  implicit val reads: Reads[ReportCardEntryDescription] = Json.reads[ReportCardEntryDescription]
}
