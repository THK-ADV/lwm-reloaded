package dao.helper

import java.time.LocalDateTime

import scala.concurrent.Future

import database.UniqueTable
import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

trait Updated[T <: Table[DbModel] & UniqueTable, DbModel <: UniqueDbEntity] {
  self: Core & Expandable[DbModel] & Accessible[T, DbModel] & Added[T, DbModel] & Retrieved[T, DbModel, ?] =>

  protected def shouldUpdate(existing: DbModel, toUpdate: DbModel): Boolean

  final def update(entity: DbModel): Future[DbModel] = db.run(updateQuery(entity))

  final def updateMany(entities: List[DbModel]): Future[List[DbModel]] =
    db.run(updateManyQuery(entities)).map(_ => entities)

  final def updateQuery(entity: DbModel): DBIOAction[DbModel, NoStream, Effect.All] =
    updateManyQuery(Seq(entity)).map(_ => entity)

  /** Updates all entities or none of them. If an id is repeated, the last entity wins. */
  final def updateManyQuery(entities: Seq[DbModel]): DBIOAction[Seq[DbModel], NoStream, Effect.All] = {
    val latest = entities.iterator.map(e => e.id -> e).toMap
    val rows   = byIds(latest.keys)

    (for {
      existing <- filterValidOnly(rows).forUpdate.result
      _        <- ensureUpdatable(entities, existing)
      _        <- upsert(latest.values.toSeq)
      _        <- rows.map(_.lastModified).update(LocalDateTime.now.timestamp)
      _        <- expand(_.expandUpdateOf(latest.values.toSeq))
    } yield entities).transactionally
  }

  private def ensureUpdatable(entities: Seq[DbModel], existing: Seq[DbModel]): DBIOAction[Unit, NoStream, Effect] = {
    val byId  = existing.iterator.map(e => e.id -> e).toMap
    val error = entities.iterator.flatMap { entity =>
      byId.get(entity.id) match {
        case None                                   => Some(NoEntityFound)
        case Some(old) if shouldUpdate(old, entity) => None
        case Some(old)                              => Some(ModelAlreadyExists(entity, old))
      }
    }
    error.nextOption().fold[DBIOAction[Unit, NoStream, Effect]](DBIO.successful(()))(DBIO.failed)
  }
}
