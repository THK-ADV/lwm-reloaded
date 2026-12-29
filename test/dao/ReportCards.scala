package dao

import java.util.UUID

import scala.concurrent.ExecutionContext

import database._
import slick.jdbc.PostgresProfile.api._

/** Report cards with their entry types. The application writes and reads them in SQL only. */
object ReportCards {
  val cards = TableQuery[ReportCardEntryTable]
  val types = TableQuery[ReportCardEntryTypeTable]

  def of(labwork: UUID)(implicit ctx: ExecutionContext): DBIO[Seq[(ReportCardEntryDb, Seq[ReportCardEntryTypeDb])]] =
    cards
      .filter(_.labwork === labwork)
      .joinLeft(types)
      .on(_.id === _.reportCardEntry)
      .result
      .map(_.groupMap(_._1)(_._2).view.mapValues(_.flatten).toSeq)
}
