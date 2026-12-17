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

  final def invalidateSingle(id: UUID): DBIOAction[DbModel, NoStream, Effect.All] =
    invalidateSingleQuery(filterValidOnly(_.id === id))

  /** Lock the matching row before expanding the deletion so ownership cannot change under the predicate. */
  final def invalidateSingleQuery(query: Query[T, DbModel, Seq]): DBIOAction[DbModel, NoStream, Effect.All] =
    query.forUpdate.exactlyOne { entity =>
      val now = LocalDateTime.now.timestamp

      for {
        updated <- filterValidOnly(_.id === entity.id)
          .map(t => (t.lastModified, t.invalidated))
          .update((now, Some(now)))
        _ <- if (updated == 1) expand(_.expandDeleteOf(entity)) else DBIO.failed(NoEntityFound)
      } yield entity
    }.transactionally

  final def deleteHardQuery(id: UUID): FixedSqlAction[Int, NoStream, Effect.Write] =
    tableQuery.filter(_.id === id).delete
}
