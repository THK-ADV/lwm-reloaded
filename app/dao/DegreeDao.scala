package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.TableFilter
import database.DegreeDb
import database.DegreeTable
import models.Degree
import slick.jdbc.PostgresProfile.api._

object DegreeDao extends TableFilter[DegreeTable] {
  def idFilter(id: UUID): TableFilterPredicate = TableFilter.idFilter(id)

  def labelFilter(label: String): TableFilterPredicate = TableFilter.labelFilterLike(label)

  def abbreviationFilter(abbreviation: String): TableFilterPredicate = TableFilter.abbreviationFilter(abbreviation)
}

trait DegreeDao extends AbstractDao[DegreeTable, DegreeDb, Degree] {

  import DegreeDao.abbreviationFilter

  override val tableQuery: TableQuery[DegreeTable] = TableQuery[DegreeTable]

  protected override def shouldUpdate(existing: DegreeDb, toUpdate: DegreeDb): Boolean =
    existing.abbreviation == toUpdate.abbreviation

  protected override def existsQuery(entity: DegreeDb): Query[DegreeTable, DegreeDb, Seq] =
    filterBy(List(abbreviationFilter(entity.abbreviation)))

  protected override def toAtomic(query: Query[DegreeTable, DegreeDb, Seq]): Future[Seq[Degree]] = toUniqueEntity(query)

  protected override def toUniqueEntity(query: Query[DegreeTable, DegreeDb, Seq]): Future[Seq[Degree]] =
    db.run(query.result.map(_.map(_.toUniqueEntity)))
}

final class DegreeDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext) extends DegreeDao
