package service.sheet

import java.time.format.DateTimeFormatter
import java.time.LocalDate

import scala.util.Try

import models.ReportCardSummary
import org.apache.commons.io.output.ByteArrayOutputStream
import org.apache.poi.ss.usermodel.IndexedColors

object ReportCardEntryExport extends DefaultExportTemplate {

  def createSheet(summaries: Seq[ReportCardSummary], labwork: String): Try[ByteArrayOutputStream] = {
    val sheet = Sheet(
      s"Detailierte Praktikumsergebnisse für $labwork",
      header(labwork),
      rowHeader(),
      content(summaries),
      defaultFooter()
    )
    SheetService.createSheet(sheet)(_ => ())
  }

  private def today(): String =
    LocalDate.now.format(DateTimeFormatter.ofPattern("dd.MM.yy"))

  private def header(labwork: String): SheetHeader =
    SheetHeader(labwork, "", today())

  private def rowHeader(): RowHeader = {
    import Fraction._

    RowHeader(
      List(
        Row("#")             -> Low,
        Row("CampusID")      -> Medium,
        Row("Nachname")      -> AutoFit,
        Row("Vorname")       -> AutoFit,
        Row("MatrikelNr.")   -> Medium,
        Row("Anwesenheiten") -> Low,
        Row("Testate")       -> Low,
        Row("Bonus")         -> Low,
      ),
      IndexedColors.GREY_25_PERCENT,
      repeating = true
    )
  }

  private def content(summaries: Seq[ReportCardSummary]): List[List[Row]] =
    summaries.iterator.zipWithIndex.map {
      case (summary, index) =>
        List(
          Row((index + 1).toString),
          Row(summary.campusId),
          Row(summary.lastname),
          Row(summary.firstname),
          Row(summary.registrationId),
          Row(summary.attendances.toString),
          Row(summary.certificates.toString),
          Row(summary.bonus.toString),
        )
    }.toList
}
