package controllers.helper

import scala.concurrent.Future

import play.api.libs.json._
import play.api.mvc.AnyContent
import play.api.mvc.Request
import utils.Ops.OptionOps

trait JsonParser {

  protected final def parseJson[R: Reads](request: Request[AnyContent]): Future[R] =
    Future.fromTry(
      request.body.asJson
        .toTry("json body is required")
        .flatMap(json => JsResult.toTry(json.validate[R], error => new Throwable(JsError.toJson(error).toString)))
    )
}
