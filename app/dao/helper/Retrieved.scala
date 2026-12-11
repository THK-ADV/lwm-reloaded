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

  protected def toAtomic(query: Query[T, DbModel, Seq]): Future[Seq[LwmModel]]

  protected def toUniqueEntity(query: Query[T, DbModel, Seq]): Future[Seq[LwmModel]]

  final def filterBy(
      tableFilter: List[T => Rep[Boolean]],
      validOnly: Boolean = true,
      sinceLastModified: Option[String] = None
  ): Query[T, DbModel, Seq] = {
    val query = tableFilter match {
      case h :: t =>
        t.foldLeft(tableQuery.filter(h.apply)) { (query, nextFilter) =>
          query.filter(nextFilter.apply)
        }
      case _ => tableQuery
    }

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
    tableQuery
      .filter(_.id.inSet(ids))
      .filterBy(validOnly, sinceLastModified)
      .retrieve(atomic)

  final def getManyQuery(
      ids: List[UUID],
      atomic: Boolean = true,
      validOnly: Boolean = true,
      sinceLastModified: Option[String] = None
  ) =
    tableQuery
      .filter(_.id.inSet(ids))
      .filterBy(validOnly, sinceLastModified)

  final def getSingle(
      id: UUID,
      atomic: Boolean = true,
      validOnly: Boolean = true,
      sinceLastModified: Option[String] = None
  ): Future[Option[LwmModel]] =
    tableQuery
      .filter(_.id === id)
      .take(1)
      .filterBy(validOnly, sinceLastModified)
      .retrieve(atomic)
      .map(_.headOption)

  final def getSingleWhere(
      where: T => Rep[Boolean],
      atomic: Boolean = true,
      validOnly: Boolean = true,
      sinceLastModified: Option[String] = None
  ): Future[Option[LwmModel]] =
    tableQuery
      .filter(where)
      .take(1)
      .filterBy(validOnly, sinceLastModified)
      .retrieve(atomic)
      .map(_.headOption)

  final def filter(
      where: T => Rep[Boolean],
      atomic: Boolean = true,
      validOnly: Boolean = true,
      sinceLastModified: Option[String] = None
  ): Future[Seq[LwmModel]] =
    tableQuery
      .filter(where)
      .filterBy(validOnly, sinceLastModified)
      .retrieve(atomic)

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
