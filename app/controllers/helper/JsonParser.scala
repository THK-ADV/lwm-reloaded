package controllers.helper

import java.time.LocalDate
import java.time.LocalDateTime
import java.time.LocalTime
import java.util.UUID

import scala.util.Failure
import scala.util.Success
import scala.util.Try

import play.api.libs.json._
import play.api.mvc.AnyContent
import play.api.mvc.Request

trait JsonParser {

  implicit def listReads[R](implicit r: Reads[R]): Reads[List[R]] = Reads.list[R](using r)

  implicit def listWrites[W](implicit w: Writes[W]): Writes[List[W]] = Writes.list[W](using w)

  implicit def seqWrites[W](implicit w: Writes[W]): Writes[Seq[W]] = Writes.seq[W](using w)

  protected final def parseJson[R](request: Request[AnyContent])(implicit reads: Reads[R]): Try[R] =
    unwrap(request).flatMap(js => validate(js)(using reads))

  protected final def parseJsonArray[R](request: Request[AnyContent])(implicit reads: Reads[List[R]]): Try[List[R]] =
    unwrap(request).flatMap(js => validate(js)(using reads))

  protected def validate[A](json: JsValue)(implicit reads: Reads[A]): Try[A] = asTry(json.validate[A])

  protected def unwrap(request: Request[AnyContent]): Try[JsValue] =
    request.body.asJson match {
      case Some(json) => Success(json)
      case None       => Failure(new Throwable("json body is required"))
    }

  protected def asTry[A](r: JsResult[A]): Try[A] =
    r.fold[Try[A]](
      errors => Failure(new Throwable(JsError.toJson(errors).toString)),
      success => Success(success)
    )

  protected def string[A <: JsReadable](r: A): JsResult[String] = r.validate[String]

  protected def int[A <: JsReadable](r: A): JsResult[Int] = r.validate[Int]

  protected def bool[A <: JsReadable](r: A): JsResult[Boolean] = r.validate[Boolean]

  protected def uuid[A <: JsReadable](r: A): JsResult[UUID] = string(r).map(UUID.fromString)

  protected def dateTime[A <: JsReadable](r: A)(implicit reads: Reads[LocalDateTime]): JsResult[LocalDateTime] =
    r.validate[LocalDateTime]

  protected def localTime[A <: JsReadable](r: A)(implicit reads: Reads[LocalTime]): JsResult[LocalTime] =
    r.validate[LocalTime]

  protected def localDate[A <: JsReadable](r: A)(implicit reads: Reads[LocalDate]): JsResult[LocalDate] =
    r.validate[LocalDate]
}
