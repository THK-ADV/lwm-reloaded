package dao

import database.CourseDb
import database.CourseTable
import database.UserTable
import models._
import slick.dbio.Effect.Write

class CourseDaoSpec extends AbstractDaoSpec[CourseTable, CourseDb, CourseLike] {

  import AbstractDaoSpec._
  import slick.jdbc.PostgresProfile.api._

  protected override val dao: CourseDao = app.injector.instanceOf(classOf[CourseDao])

  private val privateEmployees = populateEmployees(2, prefix = "extra-")

  protected override val dbEntity: CourseDb =
    CourseDb("label", "description", "abbreviation", privateEmployees.head.id, 3)

  protected override val invalidDuplicateOfDbEntity: CourseDb =
    dbEntity.copy(label = "new label")

  protected override val invalidUpdateOfDbEntity: CourseDb =
    dbEntity.copy(label = "updated label", lecturer = privateEmployees.last.id)

  protected override val validUpdateOnDbEntity: CourseDb =
    dbEntity.copy(label = "updated label", semesterIndex = 42, description = "new sec", abbreviation = "new abbrev")

  protected override val dbEntities: List[CourseDb] = courses

  protected override val dependencies: DBIOAction[Unit, NoStream, Write] = DBIO.seq(
    TableQuery[UserTable].forceInsertAll(employees ++ privateEmployees)
  )

  protected override val lwmAtom: CourseLike = CourseAtom(
    validUpdateOnDbEntity.label,
    validUpdateOnDbEntity.description,
    validUpdateOnDbEntity.abbreviation,
    privateEmployees.head.toUniqueEntity,
    validUpdateOnDbEntity.semesterIndex,
    validUpdateOnDbEntity.id
  )

  protected override def name: String = "course"
}
