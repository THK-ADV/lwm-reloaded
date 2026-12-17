package dao.helper

import models.UniqueDbEntity
import slick.dbio.Effect.Write
import slick.jdbc.PostgresProfile.api._

/** Writes the rows of other tables that belong to an entity. */
trait DatabaseExpander[DbModel <: UniqueDbEntity] {
  def expandCreationOf(entity: DbModel): DBIOAction[Any, NoStream, Write]

  def expandDeleteOf(entity: DbModel): DBIOAction[Any, NoStream, Write]

  def expandUpdateOf(entity: DbModel): DBIOAction[Any, NoStream, Write] =
    expandDeleteOf(entity) >> expandCreationOf(entity)
}
