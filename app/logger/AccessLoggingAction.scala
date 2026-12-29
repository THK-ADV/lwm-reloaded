package logger

import controllers.helper.RequestOps
import play.api.mvc.Request
import play.api.mvc.Result
import play.api.Logger

object AccessLoggingAction extends RequestOps {
  lazy val logger = Logger("access")

  def log(request: Request[?], result: Result): Unit =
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
