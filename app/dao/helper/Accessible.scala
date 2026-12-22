package dao.helper

import database.UniqueTable
import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._

trait Accessible[T <: Table[DbModel] & UniqueTable, DbModel <: UniqueDbEntity] {
  def tableQuery: TableQuery[T]

  def rows: Query[T, DbModel, Seq] = tableQuery
}
