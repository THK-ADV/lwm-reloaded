package service

import java.time.LocalDate
import java.time.YearMonth
import javax.inject.Inject
import javax.inject.Singleton

import dao.SemesterDao
import database.SemesterDb
import service.actor.NaturalDescribableYear

@Singleton
final class SemesterService @Inject() (private val semesterDao: SemesterDao) {

  def createSemester(year: NaturalDescribableYear) = semesters.andThen(semesterDao.createManyPartial)(year)

  def semesters(year: NaturalDescribableYear): List[SemesterDb] = List(summerSemester(year), winterSemester(year))

  def summerSemester(year: NaturalDescribableYear) = {
    val start = LocalDate.of(year.year, 3, 1)
    val end   = LocalDate.of(year.year, 8, 31)

    makeSemester(s"Sommersemester ${year.long}", s"SoSe ${year.short}", start, end)
  }

  def winterSemester(year: NaturalDescribableYear) = {
    val nextYear = NaturalDescribableYear(year.year + 1)
    val start    = LocalDate.of(year.year, 9, 1)
    val end      = YearMonth.of(nextYear.year, 2).atEndOfMonth

    makeSemester(s"Wintersemester ${year.long}/${nextYear.long}", s"WS ${year.short}/${nextYear.short}", start, end)
  }

  private def makeSemester(label: String, abbrev: String, start: LocalDate, end: LocalDate) = {
    import utils.date.DateTimeOps.LocalDateConverter
    SemesterDb(label, abbrev, start.sqlDate, end.sqlDate, end.minusWeeks(examWeekPadding).sqlDate)
  }

  private def examWeekPadding = 2
}
