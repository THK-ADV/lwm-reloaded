package logger

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper.RequestOps
import play.api.mvc.AnyContent
import play.api.mvc.Request
import play.api.mvc.Result
import play.api.Logger

object AccessLoggingAction extends RequestOps {
  lazy val logger = Logger("access")

  def log(f: Request[AnyContent] => Future[Result])(
      request: Request[AnyContent]
  )(implicit ctx: ExecutionContext): Future[Result] =
    f(request).map { result =>
      log(request, result)
      result
    }

  private def log(request: Request[AnyContent], result: Result): Unit =
    logger.info(
      s"""
         |request: user=${request.campusId}
         |method=${request.method}
         |uri=${request.uri}
         |remote-address=${request.remoteAddress}
         |req_body=${request.body}
         |resp_status=${result.header.status}""".stripMargin
    )
}
