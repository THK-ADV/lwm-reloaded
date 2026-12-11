package dao

import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.TableFilter
import dao.helper.TableFilter.onDateFilter
import dao.helper.TableFilter.onEndFilter
import dao.helper.TableFilter.onStartFilter
import dao.helper.TableFilter.roomFilter
import database.ReportCardRescheduledDb
import database.ReportCardRescheduledTable
import models._
import slick.jdbc.PostgresProfile.api._

trait ReportCardRescheduledDao
    extends AbstractDao[ReportCardRescheduledTable, ReportCardRescheduledDb, ReportCardRescheduledLike] {

  import TableFilter.reportCardEntryFilter
  import utils.date.DateTimeOps._

  override val tableQuery = TableQuery[ReportCardRescheduledTable]

  protected override def toAtomic(
      query: Query[ReportCardRescheduledTable, ReportCardRescheduledDb, Seq]
  ): Future[Seq[ReportCardRescheduledLike]] = {
    val mandatory = for {
      q <- query
      r <- q.roomFk
    } yield (q, r)

    db.run(mandatory.result.map(_.map {
      case (entry, room) =>
        ReportCardRescheduledAtom(
          entry.date.localDate,
          entry.start.localTime,
          entry.end.localTime,
          room.toUniqueEntity,
          entry.reason,
          entry.lastModified.dateTime,
          entry.id
        )
    }))
  }

  protected override def toUniqueEntity(
      query: Query[ReportCardRescheduledTable, ReportCardRescheduledDb, Seq]
  ): Future[Seq[ReportCardRescheduledLike]] = {
    db.run(query.result.map(_.map(_.toUniqueEntity)))
  }

  protected override def existsQuery(
      entity: ReportCardRescheduledDb
  ): Query[ReportCardRescheduledTable, ReportCardRescheduledDb, Seq] = {
    filterBy(
      List(
        reportCardEntryFilter(entity.reportCardEntry),
        onDateFilter(entity.date),
        onStartFilter(entity.start),
        onEndFilter(entity.end),
        roomFilter(entity.room)
      )
    )
  }

  protected override def shouldUpdate(existing: ReportCardRescheduledDb, toUpdate: ReportCardRescheduledDb): Boolean =
    false
}

final class ReportCardRescheduledDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext)
    extends ReportCardRescheduledDao
