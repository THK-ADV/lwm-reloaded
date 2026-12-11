package models

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import play.api.libs.functional.syntax._
import play.api.libs.json._
import utils.date.DateTimeJsonFormatter._
import utils.Ops.JsPathX

sealed trait ReportCardEntryLike extends UniqueEntity {
  def labworkId: UUID

  def date: LocalDate

  def start: LocalTime

  def end: LocalTime

  def assignmentIndex: Int

  def studentId: UUID

  def entryTypes: Set[ReportCardEntryType]
}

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
) extends ReportCardEntryLike {
  override def labworkId = labwork

  override def studentId = student
}

case class ReportCardEntryProtocol(
    student: UUID,
    labwork: UUID,
    label: String,
    date: LocalDate,
    start: LocalTime,
    end: LocalTime,
    room: UUID
)

case class ReportCardEntryAtom(
    student: User,
    labwork: Labwork,
    label: String,
    date: LocalDate,
    start: LocalTime,
    end: LocalTime,
    room: Room,
    entryTypes: Set[ReportCardEntryType],
    assignmentIndex: Int,
    id: UUID
) extends ReportCardEntryLike {
  override def labworkId = labwork.id

  override def studentId = student.id
}

object ReportCardEntry {

  implicit val writes: Writes[ReportCardEntry] =
    (JsPath \ "student")
      .write[UUID]
      .and((JsPath \ "labwork").write[UUID])
      .and((JsPath \ "label").write[String])
      .and((JsPath \ "date").write[LocalDate])
      .and((JsPath \ "start").write[LocalTime])
      .and((JsPath \ "end").write[LocalTime])
      .and((JsPath \ "room").write[UUID])
      .and((JsPath \ "entryTypes").writeSet[ReportCardEntryType](using ReportCardEntryType.writes))
      .and((JsPath \ "assignmentIndex").write[Int])
      .and((JsPath \ "id").write[UUID])(Tuple.fromProductTyped[ReportCardEntry])
}

object ReportCardEntryProtocol {
  implicit val reads: Reads[ReportCardEntryProtocol] = Json.reads[ReportCardEntryProtocol]
}

object ReportCardEntryAtom {

  implicit val writes: Writes[ReportCardEntryAtom] =
    (JsPath \ "student")
      .write[User]
      .and((JsPath \ "labwork").write[Labwork](using Labwork.writes))
      .and((JsPath \ "label").write[String])
      .and((JsPath \ "date").write[LocalDate])
      .and((JsPath \ "start").write[LocalTime])
      .and((JsPath \ "end").write[LocalTime])
      .and((JsPath \ "room").write[Room](using Room.writes))
      .and((JsPath \ "entryTypes").writeSet[ReportCardEntryType](using ReportCardEntryType.writes))
      .and((JsPath \ "assignmentIndex").write[Int])
      .and((JsPath \ "id").write[UUID])(Tuple.fromProductTyped[ReportCardEntryAtom])
}

object ReportCardEntryLike {

  implicit val writes: Writes[ReportCardEntryLike] = {
    case normal: ReportCardEntry   => Json.toJson(normal)(using ReportCardEntry.writes)
    case atom: ReportCardEntryAtom => Json.toJson(atom)(using ReportCardEntryAtom.writes)
  }
}
