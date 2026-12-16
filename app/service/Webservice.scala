package service

import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import play.api.inject.ApplicationLifecycle
import play.api.libs.json.JsValue
import play.api.libs.ws.WSClient

class Webservice @Inject() (ws: WSClient, applicationLifecycle: ApplicationLifecycle) {

  def get[A](url: String)(parse: JsValue => A)(implicit executor: ExecutionContext): Future[A] =
    ws.url(url).get().map(resp => parse(resp.json))

  applicationLifecycle.addStopHook { () =>
    Future.successful(ws.close)
  }
}
