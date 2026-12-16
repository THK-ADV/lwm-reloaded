package controllers.helper

import java.util.UUID

import scala.util.Failure
import scala.util.Success
import scala.util.Try

import play.api.libs.json._
import play.api.mvc.AnyContent
import play.api.mvc.Request

trait JsonParser {

  protected final def parseJson[R](request: Request[AnyContent])(implicit reads: Reads[R]): Try[R] =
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

  protected def uuid[A <: JsReadable](r: A): JsResult[UUID] = string(r).map(UUID.fromString)
}
