package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql._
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

  /** Returns the number of updated rows, which is 0 if the entry type is not part of the course. */
  def updateFields(course: UUID, id: UUID, bool: Option[Boolean], int: Int): Future[Int]

  /** Sets the given values on the cards the students have for the assignment. Returns the number of updated rows. */
  def updateMany(
      course: UUID,
      labwork: UUID,
      students: List[UUID],
      assignmentEntry: UUID,
      entryType: String,
      bool: Option[Boolean],
      int: Option[Int]
  ): Future[Int]
}

final class ReportCardEntryTypeDaoImpl @Inject() (
    val db: Database,
    implicit val executionContext: ExecutionContext
) extends ReportCardEntryTypeDao {

  import ReportCardEntryTypeDao._
  import TableFilter.entryTypeFilter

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

  def updateFields(course: UUID, id: UUID, bool: Option[Boolean], int: Int): Future[Int] =
    db.run(sqlu"""
      update "REPORT_CARD_ENTRY_TYPE" t set "BOOL" = $bool, "INT" = $int, "LAST_MODIFIED" = localtimestamp
      from "REPORT_CARD_ENTRY" r join "LABWORK" l on l."ID" = r."LABWORK"
      where r."ID" = t."REPORT_CARD_ENTRY" and t."ID" = $id and l."COURSE" = $course and t."INVALIDATED" is null
    """)

  def updateMany(
      course: UUID,
      labwork: UUID,
      students: List[UUID],
      assignmentEntry: UUID,
      entryType: String,
      bool: Option[Boolean],
      int: Option[Int]
  ): Future[Int] = {
    import database.LwmPostgresProfile.api._

    db.run(sqlu"""
      update "REPORT_CARD_ENTRY_TYPE" t
      set "BOOL" = coalesce($bool, t."BOOL"), "INT" = coalesce($int, t."INT"), "LAST_MODIFIED" = localtimestamp
      from "REPORT_CARD_ENTRY" r
      join "LABWORK" l on l."ID" = r."LABWORK"
      join "ASSIGNMENT_ENTRY" a
        on (a."LABWORK", a."LABEL", a."INDEX") = (r."LABWORK", r."LABEL", r."ASSIGNMENT_INDEX")
      where r."ID" = t."REPORT_CARD_ENTRY" and t."ENTRY_TYPE" = $entryType and t."INVALIDATED" is null
        and r."LABWORK" = $labwork and r."STUDENT" = any($students) and r."INVALIDATED" is null
        and l."COURSE" = $course and a."ID" = $assignmentEntry and a."INVALIDATED" is null
    """)
  }
}
