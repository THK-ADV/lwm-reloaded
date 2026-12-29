package controllers

import java.util.UUID

import controllers.helper._
import dao.EntityDao
import database._
import models.UniqueDbEntity
import models.UniqueEntity
import play.api.libs.json._
import play.api.mvc._
import slick.jdbc.PostgresProfile.api._

abstract class AbstractQueryController[T <: Table[
  DbModel
] & UniqueTable, DbModel <: UniqueDbEntity, LwmModel <: UniqueEntity](cc: ControllerComponents)
    extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with RequestOps
    with JsonParser {

  import scala.concurrent.ExecutionContext.Implicits.global

  protected implicit def writes: Writes[LwmModel]

  protected def abstractDao: EntityDao[T, DbModel, LwmModel]

  def all(secureContext: SecureContext = contextFrom(GetAll)) =
    secureContext.asyncAction(_ => abstractDao.get().jsonResult)

  def get(id: UUID, secureContext: SecureContext = contextFrom(Get)) =
    secureContext.asyncAction(_ => abstractDao.getSingle(id).jsonResult(id.toString))
}
