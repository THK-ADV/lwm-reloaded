package dao

import java.util.UUID

import database.DegreeDb
import database.DegreeTable
import models.Degree
import play.api.inject.guice.GuiceableModule
import slick.dbio.Effect.Write
import slick.jdbc.PostgresProfile.api._

final class DegreeDaoSpec extends AbstractDaoSpec[DegreeTable, DegreeDb, Degree] {
  import AbstractDaoSpec.degrees

  protected override val dao: DegreeDao = app.injector.instanceOf(classOf[DegreeDao])

  protected override def name: String = "degree"

  protected override val dbEntity: DegreeDb = DegreeDb("label", "abbrev")

  protected override val invalidDuplicateOfDbEntity: DegreeDb = dbEntity.copy(id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: DegreeDb = dbEntity.copy("new label", "new abbrev")

  protected override val validUpdateOnDbEntity: DegreeDb = dbEntity.copy("new label")

  protected override val dbEntities: List[DegreeDb] = degrees

  protected override val lwmAtom: Degree = dbEntity.toUniqueEntity

  protected override def bindings: Seq[GuiceableModule] = Seq.empty

  protected override val dependencies: DBIOAction[Unit, NoStream, Write] = DBIO.seq()
}
