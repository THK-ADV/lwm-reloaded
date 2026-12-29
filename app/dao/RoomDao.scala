package dao

import javax.inject.Inject

import scala.concurrent.ExecutionContext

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
}

final class RoomDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext) extends RoomDao
