package models

import java.time.LocalDate
import java.util.UUID

import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import utils.date.DateTimeJsonFormatter._

case class Semester(
    label: String,
    abbreviation: String,
    start: LocalDate,
    end: LocalDate,
    examStart: LocalDate,
    id: UUID
) extends UniqueEntity

case class SemesterProtocol(label: String, abbreviation: String, start: LocalDate, end: LocalDate, examStart: LocalDate)

object Semester {

  implicit val writes: Writes[Semester] = Json.writes[Semester]

  def isCurrent(semester: Semester): Boolean = {
    require(!semester.end.isBefore(semester.start))
    val today = LocalDate.now
    !today.isBefore(semester.start) && today.isBefore(semester.end)
  }
}

object SemesterProtocol {
  implicit val reads: Reads[SemesterProtocol] = Json.reads[SemesterProtocol]
}
