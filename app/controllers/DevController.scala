package controllers

import controllers.helper.{JsonParser, ResultOps}
import dao.AnnotationDao
import play.api.mvc.{AbstractController, ControllerComponents}
import service.Webservice
import utils.date.DateTimeFormatterPattern

import javax.inject.Inject
import scala.concurrent.ExecutionContext

class DevController @Inject()(
  cc: ControllerComponents,
  implicit val ctx: ExecutionContext,
  val ws: Webservice,
  val dao: AnnotationDao
) extends AbstractController(cc)
  with DateTimeFormatterPattern
  with JsonParser
  with ResultOps {

  def go() = Action.async(parse.json) { request =>
    val token = request.body.\("token").as[String]
    val base = "http://praktikum.gm.fh-koeln.de:9000"

    ???
  }
}
