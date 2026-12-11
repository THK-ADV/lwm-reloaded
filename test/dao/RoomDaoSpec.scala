package dao

import java.util.UUID

import database.RoomDb
import database.RoomTable
import models.Room
import play.api.inject.guice.GuiceableModule
import slick.dbio.Effect.Write
import slick.jdbc.PostgresProfile.api._

final class RoomDaoSpec extends AbstractDaoSpec[RoomTable, RoomDb, Room] {

  import AbstractDaoSpec._

  protected override val dependencies: DBIOAction[Unit, NoStream, Write] = DBIO.seq()

  protected override def name: String = "room"

  protected override val dbEntity: RoomDb =
    RoomDb("label", "description", 0)

  protected override val invalidDuplicateOfDbEntity: RoomDb =
    dbEntity.copy(id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: RoomDb =
    dbEntity.copy(label = "updated")

  protected override val validUpdateOnDbEntity: RoomDb =
    dbEntity.copy(description = "new description", capacity = dbEntity.capacity + 1)

  protected override val dbEntities: List[RoomDb] = rooms

  protected override val lwmAtom: Room = dbEntity.toUniqueEntity

  protected override val dao: AbstractDao[RoomTable, RoomDb, Room] = app.injector.instanceOf(classOf[RoomDao])

  protected override def bindings: Seq[GuiceableModule] = Seq.empty
}
