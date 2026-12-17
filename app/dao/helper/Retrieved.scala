package dao.helper

import java.sql.Timestamp
import java.util.UUID

import scala.concurrent.Future

import database.UniqueTable
import models.UniqueDbEntity
import models.UniqueEntity
import slick.jdbc.PostgresProfile.api._
import slick.lifted.Rep

trait Retrieved[T <: Table[DbModel] & UniqueTable, DbModel <: UniqueDbEntity, LwmModel <: UniqueEntity] {
  self: Core & Accessible[T, DbModel] =>

  /** Loads the entities together with the rows of other tables that belong to them. */
  protected def toUniqueEntity(query: Query[T, DbModel, Seq]): Future[Seq[LwmModel]]

  /** Loads models which embed the entities they refer to. By default there are none. */
  protected def toAtomic(query: Query[T, DbModel, Seq]): Future[Seq[LwmModel]] = toUniqueEntity(query)

  final def filterBy(
      tableFilter: List[T => Rep[Boolean]],
      validOnly: Boolean = true,
      sinceLastModified: Option[String] = None
  ): Query[T, DbModel, Seq] = {
    val query = tableFilter.foldLeft[Query[T, DbModel, Seq]](tableQuery)((q, predicate) => q.filter(predicate))
    query.filterBy(validOnly, sinceLastModified)
  }

  final def get(
      filter: List[T => Rep[Boolean]] = List.empty,
      atomic: Boolean = true,
      validOnly: Boolean = true,
      sinceLastModified: Option[String] = None
  ): Future[Seq[LwmModel]] =
    filterBy(filter, validOnly, sinceLastModified)
      .retrieve(atomic)

  final def getByQuery(
      query: Query[T, DbModel, Seq],
      atomic: Boolean = true,
      validOnly: Boolean = true,
      sinceLastModified: Option[String] = None
  ): Future[Seq[LwmModel]] =
    query
      .filterBy(validOnly, sinceLastModified)
      .retrieve(atomic)

  final def getMany(
      ids: List[UUID],
      atomic: Boolean = true,
      validOnly: Boolean = true,
      sinceLastModified: Option[String] = None
  ): Future[Seq[LwmModel]] =
    getByQuery(byIds(ids), atomic, validOnly, sinceLastModified)

  final def getSingle(
      id: UUID,
      atomic: Boolean = true,
      validOnly: Boolean = true,
      sinceLastModified: Option[String] = None
  ): Future[Option[LwmModel]] =
    getSingleWhere(_.id === id, atomic, validOnly, sinceLastModified)

  final def getSingleWhere(
      where: T => Rep[Boolean],
      atomic: Boolean = true,
      validOnly: Boolean = true,
      sinceLastModified: Option[String] = None
  ): Future[Option[LwmModel]] =
    tableQuery.filter(where).filterBy(validOnly, sinceLastModified).take(1).retrieve(atomic).map(_.headOption)

  final def filter(
      where: T => Rep[Boolean],
      atomic: Boolean = true,
      validOnly: Boolean = true,
      sinceLastModified: Option[String] = None
  ): Future[Seq[LwmModel]] =
    getByQuery(tableQuery.filter(where), atomic, validOnly, sinceLastModified)

  final def count(
      filter: List[T => Rep[Boolean]],
      validOnly: Boolean = true,
      sinceLastModified: Option[String] = None
  ): Future[Int] = {
    val action = filterBy(filter, validOnly, sinceLastModified).length
    db.run(action.result)
  }

  final def filterValidOnly(where: T => Rep[Boolean]): Query[T, DbModel, Seq] =
    filterValidOnly(tableQuery.filter(where))

  final def filterValidOnly(query: Query[T, DbModel, Seq]): Query[T, DbModel, Seq] =
    query.filterBy(validOnly = true, None)

  extension (query: Query[T, DbModel, Seq]) {
    def retrieve(atomic: Boolean): Future[Seq[LwmModel]] = if (atomic) toAtomic(query) else toUniqueEntity(query)

    def filterBy(validOnly: Boolean, sinceLastModified: Option[String]): Query[T, DbModel, Seq] = {
      val modified = sinceLastModified.fold(query)(t => query.filter(_.lastModifiedSince(new Timestamp(t.toLong))))
      if (validOnly) modified.filter(_.isValid) else modified
    }

    def exactlyOne(
        action: DbModel => DBIOAction[DbModel, NoStream, Effect.All]
    ): DBIOAction[DbModel, NoStream, Effect.Read & Effect.All] = {
      query.result.flatMap { entities =>
        entities.size match {
          case 1 =>
            action(entities.head)
          case 0 =>
            DBIO.failed(NoEntityFound)
          case _ =>
            DBIO.failed(MultipleEntitiesFound(entities))
        }
      }
    }
  }
}
