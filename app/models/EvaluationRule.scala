package models

import java.util.UUID

import play.api.libs.json._

/**
 * A condition for passing a labwork: at least `min` passed entries of a type or, in case of the bonus, `min` points in
 * total. `entries` holds the assignment indices of the appointments that count. Without it, all of them do. A rule for
 * certificates can also count the attendance at appointments that have no certificate. `attendanceEntries` holds them.
 */
case class EvaluationRule(
    entryType: String,
    min: Int,
    entries: Option[List[Int]] = None,
    attendanceEntries: Option[List[Int]] = None
)

object EvaluationRule {

  private val entryTypes = ReportCardEntryType.all.map(_.entryType)

  implicit val reads: Reads[EvaluationRule] = Json
    .reads[EvaluationRule]
    .filter(JsonValidationError("a rule needs a known entryType, a positive min and no empty list of entries"))(rule =>
      entryTypes(rule.entryType) && rule.min > 0 && rule.entries.forall(_.nonEmpty)
    )
    .filter(JsonValidationError("only a rule for certificates can count attendances, but no empty list of them"))(
      rule => rule.attendanceEntries.forall(_.nonEmpty && rule.entryType == ReportCardEntryType.Certificate.entryType)
    )

  implicit val writes: Writes[EvaluationRule] = Json.writes[EvaluationRule]
}

/** Rules which are meant for several labworks. */
case class SharedRules(labworks: Set[UUID], rules: List[EvaluationRule])

object SharedRules {
  implicit val reads: Reads[SharedRules] =
    Json.reads[SharedRules].filter(JsonValidationError("rules need a labwork they are meant for"))(_.labworks.nonEmpty)
}
