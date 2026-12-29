package controllers.serviceResource

import java.util.UUID

import play.api.libs.json.Json
import play.api.libs.json.JsonValidationError
import play.api.libs.json.Reads

enum ExplicitEvaluationType {
  case FastForward, Fire
}

object ExplicitEvaluationType {
  implicit val reads: Reads[ExplicitEvaluationType] =
    Reads.StringReads.collect(JsonValidationError("expected kind to be either 'fastForward' or 'fire'")) {
      case "fastForward" => FastForward
      case "fire"        => Fire
    }
}

case class ExplicitEvaluationRequest(labwork: UUID, student: UUID, group: UUID, kind: ExplicitEvaluationType)

object ExplicitEvaluationRequest {
  implicit val reads: Reads[ExplicitEvaluationRequest] = Json.reads[ExplicitEvaluationRequest]
}
