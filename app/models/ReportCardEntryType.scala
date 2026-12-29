package models

import java.util.UUID

import play.api.libs.functional.syntax._
import play.api.libs.json.JsPath
import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes

case class ReportCardEntryType(
    entryType: String,
    bool: Option[Boolean] = None,
    int: Int = 0,
    id: UUID = UUID.randomUUID
) extends UniqueEntity

case class ReportCardEntryTypeProtocol(entryType: String, bool: Option[Boolean], int: Int)

object ReportCardEntryType {

  implicit val writes: Writes[ReportCardEntryType] =
    (JsPath \ "entryType")
      .write[String]
      .and((JsPath \ "bool").write[Option[Boolean]])
      .and((JsPath \ "int").write[Int])
      .and((JsPath \ "id").write[UUID])(Tuple.fromProductTyped[ReportCardEntryType])
}

object ReportCardEntryTypeProtocol {
  implicit val reads: Reads[ReportCardEntryTypeProtocol] = Json.reads[ReportCardEntryTypeProtocol]
}
