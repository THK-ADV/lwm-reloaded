package dao

import java.util.UUID

import database._
import models._
import play.api.inject.guice.GuiceableModule
import slick.dbio.DBIOAction
import slick.dbio.Effect
import slick.dbio.NoStream
import slick.jdbc.PostgresProfile.api._

final class GroupDaoSpec extends AbstractExpandableDaoSpec[GroupTable, GroupDb, GroupLike] {

  import scala.concurrent.ExecutionContext.Implicits.global
  import scala.util.Random.nextBoolean
  import scala.util.Random.nextInt
  import scala.util.Random.shuffle

  import AbstractDaoSpec._
  import GroupDao.studentFilter

  private lazy val privateStudents = populateStudents(20 * 8 * 2)(degrees)
  private lazy val privateLabs     = populateLabworks(10)(semesters, courses, degrees)

  private def takeSomeStudents(amount: Int) =
    shuffle(privateStudents).take(if (nextBoolean()) amount + nextInt(3) else amount - nextInt(3))

  "A GroupDaoSpec also" should {
    "filter by students properly" in {
      val superPrivateStudents = populateStudents(3)(degrees)
      val superPrivateStudent1 = superPrivateStudents(0)
      val superPrivateStudent2 = superPrivateStudents(1)
      val superPrivateStudent3 = superPrivateStudents(2)

      val groups = List(
        GroupDb("A", takeOneOf(privateLabs).id, takeSomeStudents(5).+:(superPrivateStudent1).map(_.id).toSet),
        GroupDb("B", takeOneOf(privateLabs).id, takeSomeStudents(5).map(_.id).toSet),
        GroupDb("C", takeOneOf(privateLabs).id, takeSomeStudents(5).+:(superPrivateStudent1).map(_.id).toSet),
        GroupDb("D", takeOneOf(privateLabs).id, takeSomeStudents(5).+:(superPrivateStudent2).map(_.id).toSet),
        GroupDb("E", takeOneOf(privateLabs).id, takeSomeStudents(5).map(_.id).toSet),
        GroupDb("F", takeOneOf(privateLabs).id, takeSomeStudents(5).+:(superPrivateStudent3).map(_.id).toSet)
      )

      runAsync(TableQuery[UserTable].forceInsertAll(superPrivateStudents))(_ => ())
      async(dao.createMany(groups))(_ should contain theSameElementsAs groups)

      async(dao.get(List(studentFilter(superPrivateStudent1.id)), atomic = false)) { g =>
        g.map(_.asInstanceOf[Group]) should contain theSameElementsAs groups
          .filter(_.members.contains(superPrivateStudent1.id))
          .map(_.toUniqueEntity)
      }

      async(dao.get(List(studentFilter(superPrivateStudent2.id)), atomic = false)) { g =>
        g.map(_.asInstanceOf[Group]) should contain theSameElementsAs List(groups(3).toUniqueEntity)
      }

      async(dao.get(List(studentFilter(superPrivateStudent3.id)), atomic = false)) { g =>
        g.map(_.asInstanceOf[Group]) should contain theSameElementsAs List(groups.last.toUniqueEntity)
      }
    }
  }

  protected override val toAdd: List[GroupDb] = populateGroups(2)(privateLabs, privateStudents)

  protected override val numberOfUpdates: Int = 5

  protected override val numberOfDeletions: Int = 5

  protected override def update(toUpdate: List[GroupDb]): List[GroupDb] =
    toUpdate.map { g =>
      g.copy(members = takeSomeStudents(g.members.size).map(_.id).toSet)
    }

  protected override def atom(dbModel: GroupDb): GroupLike =
    GroupAtom(
      dbModel.label,
      (privateLabs ++ labworks).find(_.id == dbModel.labwork).get.toUniqueEntity,
      (students ++ privateStudents).filter(s => dbModel.members.contains(s.id)).map(_.toUniqueEntity).toSet,
      dbModel.id
    )

  protected override def name: String = "groupDao"

  protected override val dbEntity: GroupDb =
    populateGroups(4)(labworks.take(1), students).head.copy(members = Set.empty)

  protected override val invalidDuplicateOfDbEntity: GroupDb = dbEntity.copy(id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: GroupDb = dbEntity.copy(label = "random")

  protected override val validUpdateOnDbEntity: GroupDb = dbEntity.copy(members = Set.empty)

  protected override val dbEntities: List[GroupDb] = populateGroups(4)(labworks.drop(1), students)

  protected override def lwmAtom: GroupLike = atom(dbEntity)

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(
      TableQuery[DegreeTable].forceInsertAll(degrees),
      TableQuery[UserTable].forceInsertAll(students ++ privateStudents ++ employees),
      TableQuery[SemesterTable].forceInsertAll(semesters),
      TableQuery[CourseTable].forceInsertAll(courses),
      TableQuery[LabworkTable].forceInsertAll(labworks ++ privateLabs)
    )

  protected override def expanderSpecs(dbModel: GroupDb, isDefined: Boolean): DBIOAction[Unit, NoStream, Effect.Read] =
    DBIO.seq(
      dao.groupMembershipQuery.filter(_.group === dbModel.id).result.map { memberships =>
        memberships.map(_.student) should contain theSameElementsAs (if (isDefined) dbModel.members else Nil)
      }
    )

  protected override val dao: GroupDao = app.injector.instanceOf(classOf[GroupDao])

  protected override def bindings: Seq[GuiceableModule] = Seq.empty
}
