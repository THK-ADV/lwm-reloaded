package dao.helper

import java.util.UUID

import scala.collection.mutable
import scala.concurrent.Future
import scala.util.Try

import database.LwmPostgresProfile
import database.UniqueTable
import models.UniqueDbEntity
import slick.dbio.Effect
import slick.jdbc.PostgresProfile.api._
import slick.jdbc.RowsPerStatement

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
    db.run(DBIO.sequence(entities.map(createQuery(_).asTry)).transactionally)

  final def createOrUpdateMany(entities: Seq[DbModel]): Future[Seq[DbModel]] =
    db.run(upsert(entities).transactionally).map(_ => entities)

  /** One JDBC batch. `LwmPostgresProfile` compiles it, because Slick's own profile does not offer bulk upserts. */
  protected final def upsert(entities: Seq[DbModel]): DBIOAction[Any, NoStream, Effect.Write] =
    LwmPostgresProfile.api
      .queryInsertActionExtensionMethods(tableQuery)
      .insertOrUpdateAll(entities, RowsPerStatement.One)

  final def createQuery(
      entity: DbModel
  ): DBIOAction[DbModel, NoStream, Effect.Read & Effect.Write & Effect.Transactional] =
    (for {
      _        <- rejectInvalid(Seq(entity))
      existing <- existsQuery(entity).result
      _        <- if (existing.isEmpty) tableQuery += entity else DBIO.failed(ModelAlreadyExists(entity, existing))
      _        <- expand(_.expandCreationOf(Seq(entity)))
    } yield entity).transactionally

  /**
   * Behaves as if the entities were created one after the other, but with a fixed number of statements. An entity fails
   * if it exists already or repeats an earlier one, and then nothing is created.
   */
  final def createManyQuery(
      entities: Seq[DbModel]
  ): DBIOAction[Seq[DbModel], NoStream, Effect.Read & Effect.Write & Effect.Transactional] =
    (for {
      _ <- rejectInvalid(entities)
      _ <- waitForOtherBatches
      _ <- rejectKnownIds(entities)
      _ <- tableQuery ++= entities
      _ <- rejectDuplicates(entities.toIndexedSeq)
      _ <- expand(_.expandCreationOf(entities))
    } yield entities).transactionally

  /**
   * Pairs the position of an entity with the ids `existsQuery` finds for it. Override it where batches are large and a
   * join with the keys is worth the extra query.
   */
  protected def existingIds(entities: IndexedSeq[DbModel]): DBIOAction[Seq[(Int, UUID)], NoStream, Effect.Read] = {
    type Match = Query[(Rep[Int], Rep[UUID]), (Int, UUID), Seq]

    // balanced, because Slick compiles a query recursively
    def union(queries: IndexedSeq[Match]): Match =
      if (queries.sizeIs == 1) queries.head
      else {
        val (left, right) = queries.splitAt(queries.size / 2)
        union(left).unionAll(union(right))
      }

    val queries = entities.zipWithIndex.map {
      case (entity, i) => existsQuery(entity).map(t => (LiteralColumn(i): Rep[Int], t.id))
    }
    DBIO.sequence(queries.grouped(100).map(union(_).result).toVector).map(_.flatten)
  }

  private def rejectInvalid(entities: Seq[DbModel]): DBIOAction[Unit, NoStream, Effect] =
    failWith(entities.iterator.flatMap(rejection).nextOption())

  /**
   * A batch is visible to others only after its commit. Without the lock a repeated request, e.g. a double click, would
   * create everything twice.
   */
  private def waitForOtherBatches: DBIOAction[Any, NoStream, Effect] = {
    val table = tableQuery.baseTableRow.tableName
    sql"select pg_advisory_xact_lock(hashtext($table))".as[String]
  }

  /** Reports a known id like any other existing entity. The insert would fail with a violated primary key. */
  private def rejectKnownIds(entities: Seq[DbModel]): DBIOAction[Unit, NoStream, Effect.Read] =
    byIds(entities.map(_.id)).result.flatMap { stored =>
      val known = mutable.Map.from(stored.map(e => e.id -> e))
      failWith(
        entities.iterator
          .map(e => (e, known.put(e.id, e)))
          .collectFirst { case (e, Some(existing)) => ModelAlreadyExists(e, Seq(existing)) }
      )
    }

  /** Runs after the insert and thereby finds stored entities and repetitions within the batch at once. */
  private def rejectDuplicates(entities: IndexedSeq[DbModel]): DBIOAction[Unit, NoStream, Effect.Read] = {
    val positions = entities.iterator.map(_.id).zipWithIndex.toMap

    existingIds(entities)
      .map(_.filter { case (i, id) => positions.get(id).forall(_ < i) })
      .flatMap { duplicates =>
        if (duplicates.isEmpty) DBIO.successful(())
        else {
          val first = duplicates.iterator.map(_._1).min
          byIds(duplicates.collect { case (`first`, id) => id }).result
            .flatMap(existing => DBIO.failed(ModelAlreadyExists(entities(first), existing)))
        }
      }
  }

  protected final def failWith(error: Option[Throwable]): DBIOAction[Unit, NoStream, Effect] =
    error.fold[DBIOAction[Unit, NoStream, Effect]](DBIO.successful(()))(DBIO.failed)
}
