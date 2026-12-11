package dao

import java.time.LocalDate
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.TableFilter
import database.SemesterDb
import database.SemesterTable
import models.Semester
import slick.jdbc.PostgresProfile
import slick.jdbc.PostgresProfile.api._

object SemesterDao extends TableFilter[SemesterTable] {

  import utils.date.DateTimeOps.LocalDateConverter

  def currentFilter(now: LocalDate = LocalDate.now): TableFilterPredicate = {
    val sqlNow = now.sqlDate
    t => t.start <= sqlNow && t.end >= sqlNow
  }

  def startFilter(start: LocalDate): TableFilterPredicate = _.start === start.sqlDate

  def endFilter(end: LocalDate): TableFilterPredicate = _.end === end.sqlDate

  def sinceFilter(date: LocalDate): TableFilterPredicate = _.start >= date.sqlDate

  def untilFilter(date: LocalDate): TableFilterPredicate = _.end <= date.sqlDate
}

trait SemesterDao extends AbstractDao[SemesterTable, SemesterDb, Semester] {

  import SemesterDao.currentFilter
  import SemesterDao.endFilter
  import SemesterDao.startFilter
  import dao.helper.TableFilter.labelFilterEquals
  import utils.date.DateTimeOps.SqlDateConverter

  override val tableQuery: TableQuery[SemesterTable] = TableQuery[SemesterTable]

  final def current = getSingleWhere(currentFilter().apply)

  protected override def shouldUpdate(existing: SemesterDb, toUpdate: SemesterDb): Boolean = {
    existing.label == toUpdate.label &&
    existing.start.localDate == toUpdate.start.localDate &&
    existing.end.localDate == toUpdate.end.localDate
  }

  protected override def existsQuery(entity: SemesterDb): PostgresProfile.api.Query[SemesterTable, SemesterDb, Seq] = {
    filterBy(
      List(labelFilterEquals(entity.label), startFilter(entity.start.localDate), endFilter(entity.end.localDate))
    )
  }

  protected override def toAtomic(
      query: PostgresProfile.api.Query[SemesterTable, SemesterDb, Seq]
  ): Future[Seq[Semester]] = toUniqueEntity(query)

  protected override def toUniqueEntity(
      query: PostgresProfile.api.Query[SemesterTable, SemesterDb, Seq]
  ): Future[Seq[Semester]] = {
    db.run(query.result.map(_.map(_.toUniqueEntity)))
  }
}

final class SemesterDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext) extends SemesterDao
