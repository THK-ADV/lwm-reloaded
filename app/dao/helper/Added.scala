package dao.helper

import scala.concurrent.Future
import scala.util.Failure
import scala.util.Try

import database.UniqueTable
import models.UniqueDbEntity
import slick.dbio.Effect
import slick.jdbc.PostgresProfile.api._

trait Added[T <: Table[DbModel] & UniqueTable, DbModel <: UniqueDbEntity] {
  self: Core & Expandable[DbModel] & Accessible[T, DbModel] =>

  protected def existsQuery(entity: DbModel): Query[T, DbModel, Seq]

  /** The reason why an entity must not be created, regardless of what is stored. */
  protected def rejection(entity: DbModel): Option[Throwable] = None

  final def create(entity: DbModel): Future[DbModel] = db.run(createQuery(entity))

  /** Creates all entities or none of them. */
  final def createMany(entities: List[DbModel]): Future[Seq[DbModel]] = db.run(createManyQuery(entities))

  /** Creates the entities that do not exist yet. Any other failure than an existing entity creates nothing. */
  final def createManyPartial(entities: List[DbModel]): Future[List[Try[DbModel]]] =
    db.run(
      DBIO
        .sequence(entities.map(createQuery(_).asTry.flatMap {
          case Failure(e) if !e.isInstanceOf[ModelAlreadyExists[?]] => DBIO.failed(e)
          case result                                               => DBIO.successful(result)
        }))
        .transactionally
    )

  final def createQuery(
      entity: DbModel
  ): DBIOAction[DbModel, NoStream, Effect.Read & Effect.Write & Effect.Transactional] =
    (for {
      _        <- rejection(entity).fold[DBIOAction[Unit, NoStream, Effect]](DBIO.successful(()))(DBIO.failed)
      existing <- existsQuery(entity).result
      _        <- if (existing.isEmpty) tableQuery += entity else DBIO.failed(ModelAlreadyExists(entity, existing))
      _        <- expand(_.expandCreationOf(entity))
    } yield entity).transactionally

  final def createManyQuery(
      entities: Seq[DbModel]
  ): DBIOAction[Seq[DbModel], NoStream, Effect.Read & Effect.Write & Effect.Transactional] =
    DBIO.sequence(entities.map(createQuery)).transactionally
}
