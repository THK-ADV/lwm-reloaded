package controllers

import javax.inject.Inject

import scala.concurrent.ExecutionContext

import controllers.helper.JsonParser
import controllers.helper.ResultOps
import dao.AnnotationDao
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import service.Webservice
import utils.date.DateTimeFormatterPattern

class DevController @Inject() (
    cc: ControllerComponents,
    implicit val ctx: ExecutionContext,
    val ws: Webservice,
    val dao: AnnotationDao
) extends AbstractController(cc)
    with DateTimeFormatterPattern
    with JsonParser
    with ResultOps {

  def go() =
    Action.async(parse.json) { request =>
      val token = request.body.\("token").as[String]
      val base  = "http://praktikum.gm.fh-koeln.de:9000"

      ???
    }
}
