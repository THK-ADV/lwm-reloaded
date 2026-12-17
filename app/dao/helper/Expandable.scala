package dao.helper

import models.UniqueDbEntity
import slick.dbio.Effect.Write
import slick.jdbc.PostgresProfile.api._

trait Expandable[DbModel <: UniqueDbEntity] {
  protected def databaseExpander: Option[DatabaseExpander[DbModel]] = None

  protected final def expand(
      f: DatabaseExpander[DbModel] => DBIOAction[Any, NoStream, Write]
  ): DBIOAction[Any, NoStream, Write] = databaseExpander.fold[DBIOAction[Any, NoStream, Write]](DBIO.successful(()))(f)
}
