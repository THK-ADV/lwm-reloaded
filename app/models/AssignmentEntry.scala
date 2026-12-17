package models

import java.util.UUID

import play.api.libs.json._

case class AssignmentEntry(
    labwork: UUID,
    index: Int,
    label: String,
    types: Set[AssignmentEntryType],
    duration: Int,
    id: UUID
) extends UniqueEntity

case class AssignmentEntryProtocol(labwork: UUID, label: String, types: Set[AssignmentEntryType], duration: Int)

case class AssignmentEntryType(entryType: String)

object AssignmentEntryProtocol {
  implicit val reads: Reads[AssignmentEntryProtocol] = Json.reads[AssignmentEntryProtocol]
}

object AssignmentEntryType {

  lazy val all         = Set(Attendance, Certificate, Bonus, Supplement)
  lazy val Attendance  = AssignmentEntryType("Anwesenheitspflichtig")
  lazy val Certificate = AssignmentEntryType("Testat")
  lazy val Bonus       = AssignmentEntryType("Bonus")
  lazy val Supplement  = AssignmentEntryType("Zusatzleistung")

  implicit val reads: Reads[AssignmentEntryType] = Json.reads[AssignmentEntryType]
}
