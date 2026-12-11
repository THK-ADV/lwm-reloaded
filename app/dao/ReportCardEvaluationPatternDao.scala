package dao

import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.TableFilter
import database.ReportCardEvaluationPatternDb
import database.ReportCardEvaluationPatternTable
import models.ReportCardEvaluationPattern
import slick.jdbc.PostgresProfile.api._
import slick.lifted.TableQuery

object ReportCardEvaluationPatternDao extends TableFilter[ReportCardEvaluationPatternTable] {
  def propertyFilter(property: String): TableFilterPredicate = _.property.toLowerCase === property.toLowerCase
}

trait ReportCardEvaluationPatternDao
    extends AbstractDao[ReportCardEvaluationPatternTable, ReportCardEvaluationPatternDb, ReportCardEvaluationPattern] {

  import ReportCardEvaluationPatternDao._
  import TableFilter.entryTypeFilter
  import TableFilter.labworkFilter

  override val tableQuery = TableQuery[ReportCardEvaluationPatternTable]

  protected override def toAtomic(
      query: Query[ReportCardEvaluationPatternTable, ReportCardEvaluationPatternDb, Seq]
  ): Future[Seq[ReportCardEvaluationPattern]] = toUniqueEntity(query)

  protected override def toUniqueEntity(
      query: Query[ReportCardEvaluationPatternTable, ReportCardEvaluationPatternDb, Seq]
  ): Future[Seq[ReportCardEvaluationPattern]] = {
    db.run(query.result.map(_.map(_.toUniqueEntity)))
  }

  protected override def existsQuery(
      entity: ReportCardEvaluationPatternDb
  ): Query[ReportCardEvaluationPatternTable, ReportCardEvaluationPatternDb, Seq] = {
    filterBy(List(propertyFilter(entity.property), entryTypeFilter(entity.entryType), labworkFilter(entity.labwork)))
  }

  protected override def shouldUpdate(
      existing: ReportCardEvaluationPatternDb,
      toUpdate: ReportCardEvaluationPatternDb
  ): Boolean = {
    existing.property == toUpdate.property &&
    existing.entryType == toUpdate.entryType &&
    existing.labwork == toUpdate.labwork
  }
}

final class ReportCardEvaluationPatternDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext)
    extends ReportCardEvaluationPatternDao
