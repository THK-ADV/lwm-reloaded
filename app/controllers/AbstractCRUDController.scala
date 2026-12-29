package controllers

import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

import database.UniqueTable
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

  /** What a client gets after a write. */
  protected def responseModel(saved: DbModel): Future[LwmModel] = Future.successful(toLwmModel(saved))

  protected def parsed(id: Option[UUID], action: DbModel => Future[DbModel])(
      implicit request: Request[AnyContent]
  ): Future[LwmModel] = {
    for {
      protocol <- parseJson(request)(using reads)
      dbModel = toDbModel(protocol, id)
      result <- action(dbModel)
      model  <- responseModel(result)
    } yield model
  }

  def create(secureContext: SecureContext = contextFrom(Create)) =
    secureContext.asyncAction { implicit request =>
      parsed(None, abstractDao.create).created
    }

  def update(id: UUID, secureContext: SecureContext = contextFrom(Update)) =
    secureContext.asyncAction { implicit request =>
      parsed(Some(id), abstractDao.update).jsonResult
    }

  def delete(id: UUID, secureContext: SecureContext = contextFrom(Delete)) =
    secureContext.asyncAction { _ =>
      abstractDao.delete(id).map(toLwmModel).jsonResult
    }
}
