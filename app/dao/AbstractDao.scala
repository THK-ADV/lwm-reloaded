package dao

import scala.concurrent.Future

import dao.helper._
import database.UniqueTable
import models.UniqueDbEntity
import models.UniqueEntity
import slick.jdbc.PostgresProfile.api._

trait EntityDao[T <: Table[DbModel] & UniqueTable, DbModel <: UniqueDbEntity, LwmModel <: UniqueEntity]
    extends Core
    with Accessible[T, DbModel]
    with Expandable[DbModel]
    with Added[T, DbModel]
    with Updated[T, DbModel]
    with Retrieved[T, DbModel, LwmModel] {

  final def transaction[R](a: DBIO[R]): Future[R] = db.run(a.transactionally)

  /** Runs both actions in one transaction. */
  final def zip[A, B](a: DBIO[A], b: DBIO[B]): Future[(A, B)] = transaction(a.zip(b))
}

trait AbstractDao[T <: Table[DbModel] & UniqueTable, DbModel <: UniqueDbEntity, LwmModel <: UniqueEntity]
    extends EntityDao[T, DbModel, LwmModel]
    with Deleted[T, DbModel]
