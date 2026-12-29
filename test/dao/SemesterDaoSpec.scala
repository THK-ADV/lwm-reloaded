package dao

import java.time.LocalDate

import base.DatabaseSpec
import base.DateGenerator
import dao.SemesterDao.endFilter
import dao.SemesterDao.startFilter
import database.SemesterDb
import slick.jdbc.JdbcProfile
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._

class SemesterDaoSpec extends DatabaseSpec with DateGenerator {

  implicit override val profile: JdbcProfile = _root_.slick.jdbc.PostgresProfile

  val dao = app.injector.instanceOf(classOf[SemesterDao])

  protected override def beforeEach(): Unit = {
    super.beforeEach()
    runAsync(dao.tableQuery.delete)(_ => ())
  }

  private def createSemester(
      i: String,
      sy: Int,
      sm: Int,
      sd: Int,
      ey: Int,
      em: Int,
      ed: Int,
      exy: Int,
      exm: Int,
      exd: Int
  ) =
    SemesterDb(
      i,
      i,
      localDate(sy, sm, sd).sqlDate,
      localDate(ey, em, ed).sqlDate,
      localDate(exy, exm, exd).sqlDate
    )

  "A SemesterDaoSpec" should {
    "filter semesters by start and end date " in {
      val semesters = List(
        createSemester("1", 2019, 3, 3, 2019, 5, 3, 2019, 6, 3),
        createSemester("2", 2020, 3, 3, 2020, 5, 3, 2020, 6, 3),
        createSemester("3", 2023, 3, 3, 2023, 5, 3, 2023, 6, 3)
      )

      val start = localDate(2019, 3, 3)
      val end   = localDate(2020, 5, 3)

      async(dao.createMany(semesters))(_ => ())

      async(dao.get(List(startFilter(start)))) { semester =>
        semester.size shouldBe 1
        semester.head.start shouldBe start
      }

      async(dao.get(List(endFilter(end)))) { semester =>
        semester.size shouldBe 1
        semester.head.end shouldBe end
      }

      async(dao.get(List(startFilter(localDate(2019, 5, 9)))))(_ shouldBe empty)
      async(dao.get(List(endFilter(localDate(2017, 1, 30)))))(_ shouldBe empty)
    }
  }
}
