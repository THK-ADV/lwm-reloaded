package dao

import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import database.RoomDb
import database.RoomTable
import models.Room
import slick.jdbc.PostgresProfile.api._

trait RoomDao extends AbstractDao[RoomTable, RoomDb, Room] {

  import dao.helper.TableFilter.labelFilterEquals

  override val tableQuery: TableQuery[RoomTable] = TableQuery[RoomTable]

  protected override def existsQuery(entity: RoomDb): Query[RoomTable, RoomDb, Seq] = {
    filterBy(List(labelFilterEquals(entity.label)))
  }

  protected override def shouldUpdate(existing: RoomDb, toUpdate: RoomDb): Boolean = {
    existing.label == toUpdate.label
  }

  protected override def toAtomic(query: Query[RoomTable, RoomDb, Seq]): Future[Seq[Room]] = toUniqueEntity(query)

  protected override def toUniqueEntity(query: Query[RoomTable, RoomDb, Seq]): Future[Seq[Room]] = {
    db.run(query.result.map(_.map(_.toUniqueEntity)))
  }
}

final class RoomDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext) extends RoomDao
