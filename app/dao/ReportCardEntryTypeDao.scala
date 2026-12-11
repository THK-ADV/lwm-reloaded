package dao

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.TableFilter
import database.ReportCardEntryTypeDb
import database.ReportCardEntryTypeTable
import models.ReportCardEntryType
import slick.jdbc.PostgresProfile.api._
import slick.lifted.TableQuery

object ReportCardEntryTypeDao extends TableFilter[ReportCardEntryTypeTable] {
  def reportCardEntryFilter(reportCardEntry: UUID): TableFilterPredicate =
    _.reportCardEntryFk.filter(_.id === reportCardEntry).exists
}

trait ReportCardEntryTypeDao extends AbstractDao[ReportCardEntryTypeTable, ReportCardEntryTypeDb, ReportCardEntryType] {

  override val tableQuery = TableQuery[ReportCardEntryTypeTable]

  def updateFields(id: UUID, bool: Option[Boolean], int: Int): Future[Int]

  def updateFields(
      users: List[UUID],
      assignmentEntry: UUID,
      labwork: UUID,
      entryType: String,
      bool: Boolean
  ): Future[Int]

  def updateFields(users: List[UUID], assignmentEntry: UUID, labwork: UUID, entryType: String, int: Int): Future[Int]
}

final class ReportCardEntryTypeDaoImpl @Inject() (
    val db: Database,
    implicit val executionContext: ExecutionContext
) extends ReportCardEntryTypeDao {

  import ReportCardEntryTypeDao._
  import TableFilter.entryTypeFilter
  import utils.date.DateTimeOps._

  protected override def toAtomic(
      query: Query[ReportCardEntryTypeTable, ReportCardEntryTypeDb, Seq]
  ): Future[Seq[ReportCardEntryType]] = toUniqueEntity(query)

  protected override def toUniqueEntity(
      query: Query[ReportCardEntryTypeTable, ReportCardEntryTypeDb, Seq]
  ): Future[Seq[ReportCardEntryType]] = {
    db.run(query.result.map(_.map(_.toUniqueEntity)))
  }

  protected override def existsQuery(
      entity: ReportCardEntryTypeDb
  ): Query[ReportCardEntryTypeTable, ReportCardEntryTypeDb, Seq] = {
    filterBy(List(entryTypeFilter(entity.entryType), reportCardEntryFilter(entity.reportCardEntry)))
  }

  protected override def shouldUpdate(existing: ReportCardEntryTypeDb, toUpdate: ReportCardEntryTypeDb): Boolean = {
    existing.entryType == toUpdate.entryType &&
    existing.reportCardEntry == toUpdate.reportCardEntry
  }

  def updateFields(id: UUID, bool: Option[Boolean], int: Int): Future[Int] =
    db.run(
      filterValidOnly(_.id === id)
        .map(f => (f.bool, f.int, f.lastModified))
        .update((bool, int, LocalDateTime.now.timestamp))
    )

  def updateFields(
      users: List[UUID],
      assignmentEntry: UUID,
      labwork: UUID,
      entryType: String,
      bool: Boolean
  ): Future[Int] = {
    val update = updateWhere(users, assignmentEntry, labwork, entryType)
      .map(e => (e.bool, e.lastModified))
      .update((Some(bool), LocalDateTime.now.timestamp))

    db.run(update)
  }

  private def updateWhere(users: List[UUID], assignmentEntry: UUID, labwork: UUID, entryType: String) =
    filterValidOnly { t =>
      t.joinReportCardEntry(e =>
        e.labwork === labwork &&
          e.joinAssignmentEntry(assignmentEntry).exists
          && e.user.inSet(users)
      ).exists &&
      t.entryType === entryType
    }

  def updateFields(
      users: List[UUID],
      assignmentEntry: UUID,
      labwork: UUID,
      entryType: String,
      int: Int
  ): Future[Int] = {
    val update = updateWhere(users, assignmentEntry, labwork, entryType)
      .map(e => (e.int, e.lastModified))
      .update((int, LocalDateTime.now.timestamp))

    db.run(update)
  }

}
