package dao

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

import database.UniqueTable
import models.UniqueDbEntity
import models.UniqueEntity
import slick.dbio.DBIOAction
import slick.dbio.NoStream
import slick.jdbc.PostgresProfile.api._

abstract class AbstractExpandableDaoSpec[T <: Table[
  DbModel
] & UniqueTable, DbModel <: UniqueDbEntity, LwmModel <: UniqueEntity]
    extends AbstractDaoSpec[T, DbModel, LwmModel] {

  private def assertEverythingOf(dbModel: List[DbModel], isDefined: Boolean): Unit = {
    async(dao.filter(_.id.inSet(dbModel.map(_.id)), atomic = false)) {
      _ should contain theSameElementsAs (if (isDefined) dbModel.map(_.toUniqueEntity) else Nil)
    }

    runAsyncSequence(dbModel.map(c => expanderSpecs(c, isDefined))*)
  }

  protected def toAdd: List[DbModel]

  protected def numberOfUpdates: Int

  protected def numberOfDeletions: Int

  protected def update(toUpdate: List[DbModel]): List[DbModel]

  protected def expanderSpecs(dbModel: DbModel, isDefined: Boolean): DBIOAction[Unit, NoStream, Effect.Read]

  s"A AbstractExpandableDaoSpec with $name " should {

    s"create $name's by expanding" in {
      async(dao.createMany(toAdd))(_ should contain theSameElementsAs toAdd)
      assertEverythingOf(toAdd, isDefined = true)
    }

    s"update few $name's by expanding" in {
      val updated = update(toAdd.take(numberOfUpdates))

      async(Future.traverse(updated)(dao.update))(_ should contain theSameElementsAs updated)
      assertEverythingOf(updated, isDefined = true)
    }

    s"delete few $name's by expanding" in {
      val toDelete             = toAdd.slice(numberOfUpdates, numberOfUpdates + numberOfDeletions)
      val remainingAfterDelete = toAdd.drop(numberOfUpdates + numberOfDeletions)

      async(Future.traverse(toDelete)(e => dao.invalidate(e.id)))(_.size shouldBe toDelete.size)
      assertEverythingOf(toDelete, isDefined = false)
      assertEverythingOf(remainingAfterDelete, isDefined = true)
    }
  }
}
