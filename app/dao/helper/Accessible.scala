package dao.helper

import java.util.UUID

import dao.helper.UuidColumn._
import database.UniqueTable
import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._

trait Accessible[T <: Table[DbModel] & UniqueTable, DbModel <: UniqueDbEntity] {
  protected def tableQuery: TableQuery[T]

  protected final def byIds(ids: Iterable[UUID]): Query[T, DbModel, Seq] = tableQuery.filter(_.id.isAnyOf(ids))
}
