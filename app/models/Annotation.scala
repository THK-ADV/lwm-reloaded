package models

import java.time.LocalDateTime
import java.util.UUID

import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import utils.date.DateTimeJsonFormatter.writeLocalDateTime

case class Annotation(reportCardEntry: UUID, author: UUID, message: String, lastModified: LocalDateTime, id: UUID)
    extends UniqueEntity

case class AnnotationProtocol(reportCardEntry: UUID, author: UUID, message: String)

object Annotation {
  implicit val writes: Writes[Annotation] = Json.writes[Annotation]
}

object AnnotationProtocol {
  implicit val reads: Reads[AnnotationProtocol] = Json.reads[AnnotationProtocol]
}
