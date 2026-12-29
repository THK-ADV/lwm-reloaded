package dao

import java.sql.Timestamp
import java.util.UUID

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure
import scala.util.Try

import dao.helper.ModelAlreadyExists
import dao.helper.MultipleEntitiesFound
import dao.helper.NoEntityFound
import database.UniqueTable
import models.UniqueDbEntity
import models.UniqueDbModel
import models.UniqueEntity
import slick.jdbc.PostgresProfile.api._

/** Access to one table. */
trait TableDao[T <: Table[DbModel], DbModel] {
  def db: Database

  protected implicit def executionContext: ExecutionContext

  def tableQuery: TableQuery[T]

  def rows: Query[T, DbModel, Seq] = tableQuery

  final def transaction[R](a: DBIO[R]): Future[R] = db.run(a.transactionally)

  final def filterBy(filters: List[T => Rep[Boolean]]): Query[T, DbModel, Seq] = filters.foldLeft(rows)(_ filter _)

  final def count(filters: List[T => Rep[Boolean]]): Future[Int] = db.run(filterBy(filters).length.result)
}

/** Writes entities unless their natural key is taken, together with the rows of other tables that belong to them. */
trait WriteDao[T <: Table[DbModel] & UniqueTable, DbModel <: UniqueDbEntity] extends TableDao[T, DbModel] {

  protected def existsQuery(entity: DbModel): Query[T, DbModel, Seq]

  protected def shouldUpdate(existing: DbModel, toUpdate: DbModel): Boolean

  protected def insertRelated(entity: DbModel): DBIO[Any] = DBIO.unit

  protected def deleteRelated(id: UUID): DBIO[Any] = DBIO.unit

  final def create(entity: DbModel): Future[DbModel] = db.run(createQuery(entity))

  /** Creates all entities or none of them. */
  final def createMany(entities: List[DbModel]): Future[Seq[DbModel]] =
    transaction(DBIO.sequence(entities.map(createQuery)))

  /** Creates the entities that do not exist yet. Any other failure than an existing entity creates nothing. */
  final def createManyPartial(entities: List[DbModel]): Future[List[Try[DbModel]]] =
    transaction(DBIO.sequence(entities.map(createQuery(_).asTry.flatMap {
      case Failure(e) if !e.isInstanceOf[ModelAlreadyExists[?]] => DBIO.failed(e)
      case result                                               => DBIO.successful(result)
    })))

  final def delete(id: UUID): Future[DbModel] = db.run(deleteSingle(id))

  final def update(entity: DbModel): Future[DbModel] = db.run(updateQuery(entity))

  final def createQuery(entity: DbModel): DBIO[DbModel] =
    (for {
      existing <- existsQuery(entity).result
      _        <- if (existing.isEmpty) tableQuery += entity else DBIO.failed(ModelAlreadyExists(entity, existing))
      _        <- insertRelated(entity)
    } yield entity).transactionally

  final def updateQuery(entity: DbModel): DBIO[DbModel] = {
    val row = rows.filter(_.id === entity.id)

    (for {
      existing <- row.forUpdate.result.headOption
      _        <- existing match {
        case None                                   => DBIO.failed(NoEntityFound)
        case Some(old) if shouldUpdate(old, entity) => row.update(entity)
        case Some(old)                              => DBIO.failed(ModelAlreadyExists(entity, old))
      }
      _ <- deleteRelated(entity.id)
      _ <- insertRelated(entity)
    } yield entity).transactionally
  }

  final def deleteSingle(id: UUID): DBIO[DbModel] = deleteSingleQuery(rows.filter(_.id === id))

  /** Lock the matching row before deleting it so ownership cannot change under the predicate. */
  final def deleteSingleQuery(query: Query[T, DbModel, Seq]): DBIO[DbModel] =
    query.forUpdate
      .take(2)
      .result
      .flatMap {
        case Seq(entity) => tableQuery.filter(_.id === entity.id).delete.map(_ => entity)
        case Seq()       => DBIO.failed(NoEntityFound)
        case entities    => DBIO.failed(MultipleEntitiesFound(entities))
      }
      .transactionally
}

/** Also loads models and offers what the generic controllers need. */
trait AbstractDao[T <: Table[DbModel] & UniqueTable, DbModel <: UniqueDbModel[LwmModel], LwmModel <: UniqueEntity]
    extends WriteDao[T, DbModel] {

  protected def toUniqueEntity(query: Query[T, DbModel, Seq]): Future[Seq[LwmModel]] =
    db.run(query.result.map(_.map(_.toUniqueEntity)))

  /** Loads models which embed the entities they refer to. By default there are none. */
  protected def toAtomic(query: Query[T, DbModel, Seq]): Future[Seq[LwmModel]] = toUniqueEntity(query)

  final def get(
      filters: List[T => Rep[Boolean]] = List.empty,
      atomic: Boolean = true,
      sinceLastModified: Option[String] = None
  ): Future[Seq[LwmModel]] = {
    val query = filterBy(filters)
    retrieve(sinceLastModified.fold(query)(t => query.filter(_.lastModifiedSince(new Timestamp(t.toLong)))), atomic)
  }

  final def getSingle(id: UUID, atomic: Boolean = true): Future[Option[LwmModel]] =
    retrieve(rows.filter(_.id === id), atomic).map(_.headOption)

  final def filter(where: T => Rep[Boolean], atomic: Boolean = true): Future[Seq[LwmModel]] =
    retrieve(rows.filter(where), atomic)

  private def retrieve(query: Query[T, DbModel, Seq], atomic: Boolean) =
    if (atomic) toAtomic(query) else toUniqueEntity(query)
}
