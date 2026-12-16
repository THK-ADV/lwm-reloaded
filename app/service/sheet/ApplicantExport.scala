package service.sheet

import java.time.format.DateTimeFormatter

import scala.util.Try

import dao.LabworkHeader
import models.helper.Applicant
import org.apache.commons.io.output.ByteArrayOutputStream
import org.apache.poi.ss.usermodel.IndexedColors

object ApplicantExport extends DefaultExportTemplate {

  def createSheet(applicants: Seq[Applicant], labwork: LabworkHeader): Try[ByteArrayOutputStream] = {
    val sheet =
      Sheet(
        s"Anmeldungen für ${labwork.label}",
        defaultHeader(labwork.course, labwork.lecturer, labwork.degree),
        rowHeader(),
        content(applicants),
        defaultFooter()
      )
    SheetService.createSheet(sheet)(_ => ())
  }

  private def rowHeader(): RowHeader = {
    import Fraction._

    RowHeader(
      List(
        Row("#")                -> Low,
        Row("GMID")             -> Medium,
        Row("Nachname")         -> AutoFit,
        Row("Vorname")          -> AutoFit,
        Row("Anmeldezeitpunkt") -> AutoFit
      ),
      IndexedColors.GREY_25_PERCENT,
      repeating = true
    )
  }

  private def content(applicants: Seq[Applicant]): List[List[Row]] =
    applicants.iterator.zipWithIndex
      .map {
        case (applicant, index) =>
          List(
            Row((index + 1).toString),
            Row(applicant.systemId),
            Row(applicant.lastname),
            Row(applicant.firstname),
            Row(applicant.lastModified.format(DateTimeFormatter.ofPattern("dd.MM.yy"))),
          )
      }
      .toList
}
