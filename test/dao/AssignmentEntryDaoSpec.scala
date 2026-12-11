package dao

import java.util.UUID

import scala.util.Random.nextInt

import database._
import models._
import play.api.inject.guice.GuiceableModule
import slick.jdbc.PostgresProfile.api._

final class AssignmentEntryDaoSpec
    extends AbstractExpandableDaoSpec[AssignmentEntryTable, AssignmentEntryDb, AssignmentEntryLike] {

  import scala.concurrent.ExecutionContext.Implicits.global

  import AbstractDaoSpec._

  def assignmentEntries(labwork: LabworkDb, number: Int) = {
    val types = AssignmentEntryType.all

    (0 until number).map { i =>
      val id = UUID.randomUUID
      val ts = types.take(nextInt(types.size - 1) + 1).map(t => AssignmentEntryTypeDb(id, t.entryType))
      AssignmentEntryDb(labwork.id, i, i.toString, ts, i, id = id)
    }.toSet
  }

  protected override def name: String = "assignmentEntry"

  protected override val dbEntity: AssignmentEntryDb =
    AssignmentEntryDb(labworks.head.id, 0, "label", Set.empty, 1)

  protected override val invalidDuplicateOfDbEntity: AssignmentEntryDb =
    dbEntity.copy(id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: AssignmentEntryDb =
    dbEntity.copy(index = 1)

  protected override val validUpdateOnDbEntity: AssignmentEntryDb =
    dbEntity.copy(label = "new label", types = Set(AssignmentEntryTypeDb(dbEntity.id, "foo")))

  protected override val dbEntities: List[AssignmentEntryDb] = labworks.slice(1, 6).tail.zipWithIndex.map {
    case (labwork, i) => AssignmentEntryDb(labwork.id, i, i.toString, Set.empty, i)
  }

  protected override val lwmAtom: AssignmentEntryLike = atom(dbEntity)

  protected override val dependencies: DBIOAction[Unit, NoStream, Effect.Write] = DBIO.seq(
    TableQuery[UserTable].forceInsertAll(employees),
    TableQuery[SemesterTable].forceInsertAll(semesters),
    TableQuery[CourseTable].forceInsertAll(courses),
    TableQuery[DegreeTable].forceInsertAll(degrees),
    TableQuery[LabworkTable].forceInsertAll(labworks)
  )

  protected override val toAdd: List[AssignmentEntryDb] = labworks.drop(6).zip(List(5, 8, 3, 9, 4)).flatMap {
    case (labwork, number) => assignmentEntries(labwork, number)
  }

  protected override val numberOfUpdates: Int = 1

  protected override val numberOfDeletions: Int = 1

  protected override def update(toUpdate: List[AssignmentEntryDb]): List[AssignmentEntryDb] = {
    toUpdate.map { chosen =>
      chosen.copy(types =
        chosen.types.drop(1) ++ Set(
          AssignmentEntryTypeDb(chosen.id, "type 1"),
          AssignmentEntryTypeDb(chosen.id, "type 2")
        )
      )
    }
  }

  protected override def atom(dbModel: AssignmentEntryDb): AssignmentEntryLike =
    AssignmentEntryAtom(
      labworks.find(_.id == dbModel.labwork).get.toUniqueEntity,
      dbModel.index,
      dbModel.label,
      dbModel.types.map(t => AssignmentEntryType(t.entryType)),
      dbModel.duration,
      dbModel.id
    )

  protected override def expanderSpecs(
      dbModel: AssignmentEntryDb,
      isDefined: Boolean
  ): DBIOAction[Unit, NoStream, Effect.Read] = {
    dao.assignmentEntryTypeQuery.filter(_.assignmentEntry === dbModel.id).result.map { types =>
      types should contain theSameElementsAs (if (isDefined) dbModel.types else Nil)
    }
  }

  protected override val dao: AssignmentEntryDao = app.injector.instanceOf(classOf[AssignmentEntryDao])

  protected override def bindings: Seq[GuiceableModule] = Seq.empty
}
