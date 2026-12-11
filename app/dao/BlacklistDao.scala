package dao

import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.TableFilter
import dao.helper.TableFilter.onEndFilter
import dao.helper.TableFilter.onStartFilter
import database.BlacklistDb
import database.BlacklistTable
import models.Blacklist
import slick.jdbc.PostgresProfile.api._

object BlacklistDao extends TableFilter[BlacklistTable] {
  def globalFilter(global: Boolean): TableFilterPredicate = _.global === global
}

trait BlacklistDao extends AbstractDao[BlacklistTable, BlacklistDb, Blacklist] {

  import TableFilter.labelFilterEquals
  import TableFilter.onDateFilter

  override val tableQuery = TableQuery[BlacklistTable]

  protected override def toAtomic(query: Query[BlacklistTable, BlacklistDb, Seq]): Future[Seq[Blacklist]] =
    toUniqueEntity(query)

  protected override def toUniqueEntity(query: Query[BlacklistTable, BlacklistDb, Seq]): Future[Seq[Blacklist]] =
    db.run(query.result.map(_.map(_.toUniqueEntity)))

  protected override def existsQuery(entity: BlacklistDb): Query[BlacklistTable, BlacklistDb, Seq] =
    if (entity.global)
      filterValidOnly(b => b.global && onDateFilter(entity.date).apply(b))
    else
      filterValidOnly(b =>
        b.global && onDateFilter(entity.date).apply(b) && onStartFilter(entity.start).apply(b) && onEndFilter(
          entity.end
        ).apply(b) ||
          onDateFilter(entity.date).apply(b) && labelFilterEquals(entity.label).apply(b)
      )

  protected override def shouldUpdate(from: BlacklistDb, to: BlacklistDb): Boolean =
    if (to.global)
      from.global == to.global && from.date == to.date
    else
      from.global == to.global && (from.date == to.date || from.label == to.label)
}

final class BlacklistDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext) extends BlacklistDao
