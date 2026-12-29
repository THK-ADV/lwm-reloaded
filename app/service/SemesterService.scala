package service

import java.time.LocalDate
import java.time.YearMonth
import javax.inject.Inject

import dao.SemesterDao
import database.SemesterDb
import utils.date.DateTimeOps.LocalDateConverter

final class SemesterService @Inject() (semesterDao: SemesterDao) {

  def createSemesters(year: Int) = semesterDao.createManyPartial(List(summerSemester(year), winterSemester(year)))

  def summerSemester(year: Int) =
    makeSemester(s"Sommersemester $year", s"SoSe ${short(year)}", LocalDate.of(year, 3, 1), LocalDate.of(year, 8, 31))

  def winterSemester(year: Int) =
    makeSemester(
      s"Wintersemester $year/${year + 1}",
      s"WS ${short(year)}/${short(year + 1)}",
      LocalDate.of(year, 9, 1),
      YearMonth.of(year + 1, 2).atEndOfMonth
    )

  private def short(year: Int) = f"${year % 100}%02d"

  private def makeSemester(label: String, abbreviation: String, start: LocalDate, end: LocalDate) =
    SemesterDb(label, abbreviation, start.sqlDate, end.sqlDate, end.minusWeeks(2).sqlDate)
}
