package models

import org.apache.pekko.util.ByteString
import play.api.http.ContentTypes
import play.api.http.Writeable

/** A JSON document serialised by PostgreSQL. It is sent as is, without parsing it on the JVM. */
final case class RawJson(value: String) extends AnyVal

object RawJson {
  implicit val writeable: Writeable[RawJson] = Writeable(json => ByteString(json.value), Some(ContentTypes.JSON))
}
