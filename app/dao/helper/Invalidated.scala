package dao.helper

import java.time.LocalDateTime
import java.util.UUID

import scala.concurrent.Future

import database.UniqueTable
import models.UniqueDbEntity
import slick.dbio.Effect
import slick.jdbc.PostgresProfile.api._
import slick.sql.FixedSqlAction
import utils.date.DateTimeOps.LocalDateTimeConverter

trait Invalidated[T <: Table[DbModel] & UniqueTable, DbModel <: UniqueDbEntity] {
  self: Core & Expandable[DbModel] & Accessible[T, DbModel] & Retrieved[T, DbModel, ?] =>

  final def invalidate(entity: DbModel): Future[DbModel] = invalidate(entity.id)

  final def invalidate(id: UUID): Future[DbModel] = db.run(invalidateSingle(id))

  final def invalidateManyEntities(entities: List[DbModel]): Future[List[DbModel]] = invalidateMany(entities.map(_.id))

  final def invalidateMany(ids: List[UUID]): Future[List[DbModel]] = db.run(invalidateManyQuery(ids))

  /** Invalidates all entities or none of them. Fails if an id is unknown, already invalid or repeated. */
  final def invalidateManyQuery(ids: List[UUID]): DBIOAction[List[DbModel], NoStream, Effect.All] =
    (for {
      found <- filterValidOnly(byIds(ids)).result
      _     <- if (found.sizeCompare(ids) == 0) invalidateRows(found) else DBIO.failed(NoEntityFound)
      byId = found.iterator.map(e => e.id -> e).toMap
    } yield ids.map(byId)).transactionally

  final def invalidateSingle(id: UUID): DBIOAction[DbModel, NoStream, Effect.All] =
    invalidateSingleQuery(filterValidOnly(_.id === id))

  final def invalidateSingleQuery(query: Query[T, DbModel, Seq]): DBIOAction[DbModel, NoStream, Effect.All] =
    query.exactlyOne(entity => invalidateRows(Seq(entity)).map(_ => entity)).transactionally

  /** Has to run in a transaction. Fails if an entity was invalidated since it was read. */
  protected final def invalidateRows(entities: Seq[DbModel]): DBIOAction[Any, NoStream, Effect.Write] = {
    val now = LocalDateTime.now.timestamp

    for {
      updated <- filterValidOnly(byIds(entities.map(_.id)))
        .map(t => (t.lastModified, t.invalidated))
        .update((now, Some(now)))
      _ <- if (updated == entities.size) expand(_.expandDeleteOf(entities)) else DBIO.failed(NoEntityFound)
    } yield ()
  }

  final def deleteHardQuery(id: UUID): FixedSqlAction[Int, NoStream, Effect.Write] =
    deleteManyHardQuery(List(id))

  final def deleteManyHardQuery(ids: List[UUID]): FixedSqlAction[Int, NoStream, Effect.Write] =
    byIds(ids).delete

  final def deleteHard(ids: List[UUID]): Future[Int] =
    db.run(deleteManyHardQuery(ids))
}
