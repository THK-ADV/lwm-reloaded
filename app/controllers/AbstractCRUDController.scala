package controllers

import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

import database.UniqueTable
import logger.AccessLoggingAction.log
import models.UniqueDbEntity
import models.UniqueEntity
import play.api.libs.json.Reads
import play.api.mvc._
import slick.jdbc.PostgresProfile.api.Table

abstract class AbstractCRUDController[Protocol, T <: Table[
  DbModel
] & UniqueTable, DbModel <: UniqueDbEntity, LwmModel <: UniqueEntity](cc: ControllerComponents)
    extends AbstractQueryController[T, DbModel, LwmModel](cc) {

  protected override def abstractDao: dao.AbstractDao[T, DbModel, LwmModel]

  protected implicit def reads: Reads[Protocol]

  protected def toDbModel(protocol: Protocol, existingId: Option[UUID]): DbModel

  private def toLwmModel(dbModel: DbModel): LwmModel = dbModel.toUniqueEntity.asInstanceOf[LwmModel]

  protected def parsed(id: Option[UUID], action: DbModel => Future[DbModel])(
      implicit request: Request[AnyContent]
  ): Future[LwmModel] = {
    for {
      protocol <- Future.fromTry(parseJson(request)(using reads))
      dbModel = toDbModel(protocol, id)
      result <- action(dbModel)
      model  <- responseModel(result.id, toLwmModel(result))
    } yield model
  }

  def create(secureContext: SecureContext = contextFrom(Create)) =
    secureContext.asyncAction(log { implicit request =>
      parsed(None, abstractDao.create).created
    })

  def update(id: String, secureContext: SecureContext = contextFrom(Update)) =
    secureContext.asyncAction(log { implicit request =>
      id.uuidF
        .flatMap(uuid => parsed(Some(uuid), abstractDao.update))
        .jsonResult
    })

  def delete(id: String, secureContext: SecureContext = contextFrom(Delete)) =
    secureContext.asyncAction(log { _ =>
      id.uuidF.flatMap(id => abstractDao.delete(id)).map(toLwmModel).jsonResult
    })
}
