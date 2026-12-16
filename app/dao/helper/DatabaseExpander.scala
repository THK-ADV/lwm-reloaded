package dao.helper

import models.UniqueDbEntity
import slick.dbio.Effect.Write
import slick.jdbc.PostgresProfile.api._

/** Writes the rows of other tables that belong to an entity. The number of statements must not depend on `entities`. */
trait DatabaseExpander[DbModel <: UniqueDbEntity] {
  def expandCreationOf(entities: Seq[DbModel]): DBIOAction[Any, NoStream, Write]

  def expandDeleteOf(entities: Seq[DbModel]): DBIOAction[Any, NoStream, Write]

  def expandUpdateOf(entities: Seq[DbModel]): DBIOAction[Any, NoStream, Write] =
    expandDeleteOf(entities) >> expandCreationOf(entities)
}
