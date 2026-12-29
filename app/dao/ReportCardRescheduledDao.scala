package dao

import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql._
import database.ReportCardRescheduledDb
import database.ReportCardRescheduledTable
import models.RawJson
import slick.jdbc.PostgresProfile.api._
import utils.Ops.ensure

object ReportCardRescheduledDao {

  /** A move `m` to the room `o`. */
  private[dao] val move =
    s"""json_build_object('id', m."ID", ${slot("m")}, 'room', ${roomLabel("o")}, 'reason', m."REASON",
       |  'lastModified', ${lastModified("m")})""".stripMargin

  /** Correlated subquery with the moves of a report card entry, oldest first. */
  def moves(reportCardEntry: String): String =
    s"""(select coalesce(json_agg($move order by m."LAST_MODIFIED"), '[]')
       |  from "REPORT_CARD_RESCHEDULED" m join "ROOMS" o on o."ID" = m."ROOM"
       |  where m."REPORT_CARD_ENTRY" = $reportCardEntry."ID")""".stripMargin
}

trait ReportCardRescheduledDao {

  /** Moves a report card entry to a slot it was not moved to before. */
  def create(move: ReportCardRescheduledDb): Future[RawJson]
}

final class ReportCardRescheduledDaoImpl @Inject() (db: Database, private implicit val ctx: ExecutionContext)
    extends ReportCardRescheduledDao {

  private val moves = TableQuery[ReportCardRescheduledTable]

  def create(move: ReportCardRescheduledDb): Future[RawJson] = {
    val repeated = moves.filter(m =>
      m.reportCardEntry === move.reportCardEntry && m.date === move.date && m.start === move.start &&
        m.end === move.end && m.room === move.room
    )

    db.run((for {
      exists <- repeated.exists.result
      _      <- ensure(!exists, "model already exists")
      _      <- moves += move
      json   <- sql"""
        select #${ReportCardRescheduledDao.move}
        from "REPORT_CARD_RESCHEDULED" m join "ROOMS" o on o."ID" = m."ROOM"
        where m."ID" = ${move.id}
      """.as[RawJson].head
    } yield json).transactionally)
  }
}
