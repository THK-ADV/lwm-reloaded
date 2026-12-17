package dao.helper

import java.time.LocalDateTime

import scala.concurrent.Future

import database.UniqueTable
import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

trait Updated[T <: Table[DbModel] & UniqueTable, DbModel <: UniqueDbEntity] {
  self: Core & Expandable[DbModel] & Accessible[T, DbModel] & Retrieved[T, DbModel, ?] =>

  protected def shouldUpdate(existing: DbModel, toUpdate: DbModel): Boolean

  final def update(entity: DbModel): Future[DbModel] = db.run(updateQuery(entity))

  final def updateQuery(entity: DbModel): DBIOAction[DbModel, NoStream, Effect.All] = {
    val row = filterValidOnly(_.id === entity.id)

    (for {
      existing <- row.forUpdate.result.headOption
      _        <- existing match {
        case None                                   => DBIO.failed(NoEntityFound)
        case Some(old) if shouldUpdate(old, entity) => row.update(entity)
        case Some(old)                              => DBIO.failed(ModelAlreadyExists(entity, old))
      }
      _ <- row.map(_.lastModified).update(LocalDateTime.now.timestamp)
      _ <- expand(_.expandUpdateOf(entity))
    } yield entity).transactionally
  }
}
