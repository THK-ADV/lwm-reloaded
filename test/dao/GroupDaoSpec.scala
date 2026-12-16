package dao

import java.util.UUID

import database._
import models._
import slick.dbio.DBIOAction
import slick.dbio.Effect
import slick.dbio.NoStream
import slick.jdbc.PostgresProfile.api._

final class GroupDaoSpec extends AbstractExpandableDaoSpec[GroupTable, GroupDb, Group] {

  import scala.concurrent.ExecutionContext.Implicits.global
  import scala.util.Random.nextBoolean
  import scala.util.Random.nextInt
  import scala.util.Random.shuffle

  import AbstractDaoSpec._

  private lazy val privateStudents = populateStudents(20 * 8 * 2)(degrees)
  private lazy val privateLabs     = populateLabworks(10)(semesters, courses, degrees)

  private def takeSomeStudents(amount: Int) =
    shuffle(privateStudents).take(if (nextBoolean()) amount + nextInt(3) else amount - nextInt(3))

  protected override val toAdd: List[GroupDb] = populateGroups(2)(privateLabs, privateStudents)

  protected override val numberOfUpdates: Int = 5

  protected override val numberOfDeletions: Int = 5

  protected override def update(toUpdate: List[GroupDb]): List[GroupDb] =
    toUpdate.map { g =>
      g.copy(members = takeSomeStudents(g.members.size).map(_.id).toSet)
    }

  protected override def atom(dbModel: GroupDb): Group = dbModel.toUniqueEntity

  protected override def name: String = "groupDao"

  protected override val dbEntity: GroupDb =
    populateGroups(4)(labworks.take(1), students).head.copy(members = Set.empty)

  protected override val invalidDuplicateOfDbEntity: GroupDb = dbEntity.copy(id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: GroupDb = dbEntity.copy(label = "random")

  protected override val validUpdateOnDbEntity: GroupDb = dbEntity.copy(members = Set.empty)

  protected override val dbEntities: List[GroupDb] = populateGroups(4)(labworks.drop(1), students)

  protected override def lwmAtom: Group = atom(dbEntity)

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
}
