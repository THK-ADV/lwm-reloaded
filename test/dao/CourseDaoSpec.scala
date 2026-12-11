package dao

import database.CourseDb
import database.CourseTable
import database.UserTable
import models._
import play.api.inject.guice.GuiceableModule
import slick.dbio.Effect.Write
import dao.helper.TableFilter

class CourseDaoSpec extends AbstractDaoSpec[CourseTable, CourseDb, CourseLike] {

  import AbstractDaoSpec._
  import slick.jdbc.PostgresProfile.api._

  protected override val dao: CourseDao = app.injector.instanceOf(classOf[CourseDao])

  "A CourseServiceSpec " should {

    "filter courses by label" in {
      val labelFilter = List(TableFilter.labelFilterEquals("3"))
      async(dao.get(labelFilter, atomic = false))(
        _ should contain theSameElementsAs dbEntities.filter(_.label == "3").map(_.toUniqueEntity)
      )
    }

    "filter courses by semester index" in {
      val semesterIndexFilter = List(CourseDao.semesterIndexFilter(2))
      async(dao.get(semesterIndexFilter, atomic = false))(
        _ should contain theSameElementsAs dbEntities.filter(_.semesterIndex == 2).map(_.toUniqueEntity)
      )
    }

    "filter courses by abbreviation" in {
      val abbreviationFilter = List(TableFilter.abbreviationFilter("4"))
      async(dao.get(abbreviationFilter, atomic = false))(
        _ should contain theSameElementsAs dbEntities.filter(_.abbreviation == "4").map(_.toUniqueEntity)
      )
    }

    "filter courses by abbreviation and semester index" in {
      val abbreviationAndSemesterIndexFilter = List(
        TableFilter.abbreviationFilter("5"),
        CourseDao.semesterIndexFilter(2)
      )

      async(dao.get(abbreviationAndSemesterIndexFilter, atomic = false))(
        _ should contain theSameElementsAs dbEntities
          .filter(c => c.abbreviation == "5" && c.semesterIndex == 2)
          .map(_.toUniqueEntity)
      )
    }

    "filter courses by label and semester" in {
      val labelAndSemesterIndexFilter = List(
        TableFilter.labelFilterEquals("six"),
        CourseDao.semesterIndexFilter(6)
      )

      async(dao.get(labelAndSemesterIndexFilter, atomic = false))(
        _ should contain theSameElementsAs dbEntities
          .filter(course => course.label == "six" && course.semesterIndex == 6)
          .map(_.toUniqueEntity)
      )
    }
  }

  private val privateEmployees = populateEmployees(2)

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
    dbEntity.label,
    dbEntity.description,
    dbEntity.abbreviation,
    privateEmployees.head.toUniqueEntity,
    dbEntity.semesterIndex,
    dbEntity.id
  )

  protected override def name: String = "course"

  protected override def bindings: Seq[GuiceableModule] = Seq.empty
}
