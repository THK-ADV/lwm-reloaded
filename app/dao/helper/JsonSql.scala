package dao.helper

import java.util.UUID

import models.RawJson
import slick.jdbc.GetResult
import slick.jdbc.SetParameter

/**
 * Query fragments, spliced with `#`, that take the alias of a joined table and must never contain user input. `json` is
 * cheaper than `jsonb` here, because the result is only serialised.
 */
object JsonSql {

  implicit val setUuid: SetParameter[UUID]               = SetParameter(using (id, p) => p.setObject(id, java.sql.Types.OTHER))
  implicit val getUuid: GetResult[UUID]                  = GetResult(using r => r.nextObject().asInstanceOf[UUID])
  implicit val setUuidOption: SetParameter[Option[UUID]] =
    SetParameter(using (id, p) => p.setObjectOption(id, java.sql.Types.OTHER))
  implicit val getUuidOption: GetResult[Option[UUID]] = GetResult(
    using r => r.nextObjectOption().map(_.asInstanceOf[UUID])
  )
  implicit val getRawJson: GetResult[RawJson] = GetResult(using r => RawJson(r.nextString()))

  def person(user: String): String =
    s"""json_build_object('id', $user."ID", 'campusId', coalesce($user."CAMPUS_ID", '???'), 'lastname', $user."LASTNAME",
       |  'firstname', $user."FIRSTNAME")""".stripMargin

  def roomLabel(room: String): String =
    s"""json_build_object('id', $room."ID", 'label', $room."LABEL")"""

  /** `date`, `start` and `end` as key/value arguments. Matches `DateTimeJsonFormatter`. */
  def slot(table: String): String = s"""'date', $table."DATE", ${time(table)}"""

  def time(table: String): String =
    s"""'start', to_char($table."START", 'HH24:MI:SS'), 'end', to_char($table."END", 'HH24:MI:SS')"""

  /** Minute precision. Matches `DateTimeJsonFormatter`. */
  def lastModified(table: String): String =
    s"""to_char($table."LAST_MODIFIED", 'YYYY-MM-DD"T"HH24:MI')"""

  def entryTypes(reportCardEntry: String): String =
    s"""(select coalesce(json_agg(json_build_object('id', t."ID", 'entryType', t."ENTRY_TYPE", 'bool', t."BOOL",
       |    'int', t."INT")), '[]')
       |  from "REPORT_CARD_ENTRY_TYPE" t where t."REPORT_CARD_ENTRY" = $reportCardEntry."ID")""".stripMargin
}
