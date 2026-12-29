package service.sheet

import scala.util.Try

import models.ReportCardSummary
import org.apache.commons.io.output.ByteArrayOutputStream
import service.sheet.SheetService._

object ReportCardEntryExport {

  private val columns = List(
    Column("#", Small),
    Column("CampusID", Medium),
    Column("Nachname"),
    Column("Vorname"),
    Column("MatrikelNr.", Medium),
    Column("Anwesenheiten", Small),
    Column("Testate", Small),
    Column("Bonus", Small)
  )

  def createSheet(summaries: Seq[ReportCardSummary], labwork: String): Try[ByteArrayOutputStream] = {
    val rows = summaries.zipWithIndex.map {
      case (s, index) =>
        List((index + 1).toString, s.campusId, s.lastname, s.firstname, s.registrationId) ++
          List(s.attendances, s.certificates, s.bonus).map(_.toString)
    }
    SheetService.createSheet(Sheet(s"Detaillierte Praktikumsergebnisse für $labwork", labwork, "", columns, rows))()
  }
}
