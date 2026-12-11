package service.sheet

import scala.util.Try

import controllers.helper.ResultOps
import org.apache.commons.io.output.ByteArrayOutputStream
import play.api.mvc.BaseController
import play.api.mvc.Result

trait FileStreamResult {
  self: BaseController & ResultOps =>

  def toResult(stream: Try[ByteArrayOutputStream]): Result =
    stream.fold(badRequest, s => Ok(s.toByteArray).as("application/vndd.ms-excel"))
}
