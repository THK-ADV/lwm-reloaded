package dao.helper

import java.util.UUID

import scala.concurrent.Future

import database.UniqueTable
import models.UniqueDbEntity
import slick.dbio.Effect
import slick.jdbc.PostgresProfile.api._

trait Deleted[T <: Table[DbModel] & UniqueTable, DbModel <: UniqueDbEntity] {
  self: Core & Accessible[T, DbModel] =>

  final def delete(entity: DbModel): Future[DbModel] = delete(entity.id)

  final def delete(id: UUID): Future[DbModel] = db.run(deleteSingle(id))

  final def deleteSingle(id: UUID): DBIOAction[DbModel, NoStream, Effect.All] =
    deleteSingleQuery(rows.filter(_.id === id))

  /** Lock the matching row before deleting it so ownership cannot change under the predicate. */
  final def deleteSingleQuery(query: Query[T, DbModel, Seq]): DBIOAction[DbModel, NoStream, Effect.All] =
    query.forUpdate
      .take(2)
      .result
      .flatMap {
        case Seq(entity) =>
          tableQuery.filter(_.id === entity.id).delete.flatMap {
            case 1 => DBIO.successful(entity)
            case _ => DBIO.failed(NoEntityFound)
          }
        case Seq()    => DBIO.failed(NoEntityFound)
        case entities => DBIO.failed(MultipleEntitiesFound(entities))
      }
      .transactionally

}
