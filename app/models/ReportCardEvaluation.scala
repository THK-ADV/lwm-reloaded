package models

import java.time.LocalDateTime
import java.util.UUID

import play.api.libs.functional.syntax._
import play.api.libs.json.JsPath
import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import utils.date.DateTimeJsonFormatter._

sealed trait ReportCardEvaluationLike extends UniqueEntity {
  def lastModified: LocalDateTime

  def label: String

  def bool: Boolean

  def int: Int

  def labworkId: UUID

  def studentId: UUID
}

case class ReportCardEvaluation(
    student: UUID,
    labwork: UUID,
    label: String,
    bool: Boolean,
    int: Int,
    lastModified: LocalDateTime,
    id: UUID = UUID.randomUUID
) extends ReportCardEvaluationLike {
  override def labworkId = labwork

  override def studentId = student
}

case class ReportCardEvaluationProtocol(student: UUID, labwork: UUID, label: String, bool: Boolean, int: Int)

case class ReportCardEvaluationAtom(
    student: User,
    labwork: LabworkAtom,
    label: String,
    bool: Boolean,
    int: Int,
    lastModified: LocalDateTime,
    id: UUID = UUID.randomUUID
) extends ReportCardEvaluationLike {
  override def labworkId = labwork.id

  override def studentId = student.id
}

/** A student who passed all evaluations of a labwork. */
case class Graduate(lastname: String, firstname: String, registrationId: String, lastModified: LocalDateTime)

/** What the examination office needs to know about the labwork of the graduates. */
case class GraduatesLabwork(course: String, lecturer: String, degree: String)

object ReportCardEvaluation {
  implicit val writes: Writes[ReportCardEvaluation] = Json.writes[ReportCardEvaluation]
}

object ReportCardEvaluationProtocol {
  implicit val reads: Reads[ReportCardEvaluationProtocol] = Json.reads[ReportCardEvaluationProtocol]
}

object ReportCardEvaluationAtom {

  implicit val writes: Writes[ReportCardEvaluationAtom] =
    (JsPath \ "student")
      .write[User](using User.writes)
      .and((JsPath \ "labwork").write[LabworkAtom](using LabworkAtom.writes))
      .and((JsPath \ "label").write[String])
      .and((JsPath \ "bool").write[Boolean])
      .and((JsPath \ "int").write[Int])
      .and((JsPath \ "lastModified").write[LocalDateTime])
      .and((JsPath \ "id").write[UUID])(Tuple.fromProductTyped[ReportCardEvaluationAtom])
}

object ReportCardEvaluationLike {

  implicit val writes: Writes[ReportCardEvaluationLike] = {
    case normal: ReportCardEvaluation   => Json.toJson(normal)(using ReportCardEvaluation.writes)
    case atom: ReportCardEvaluationAtom => Json.toJson(atom)(using ReportCardEvaluationAtom.writes)
  }
}
