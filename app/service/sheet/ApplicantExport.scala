package service.sheet

import scala.util.Try

import dao.LabworkHeader
import models.helper.Applicant
import org.apache.commons.io.output.ByteArrayOutputStream
import service.sheet.SheetService._

object ApplicantExport {

  private val columns = List(
    Column("#", Small),
    Column("CampusID", Medium),
    Column("Nachname"),
    Column("Vorname"),
    Column("Anmeldezeitpunkt")
  )

  def createSheet(applicants: Seq[Applicant], labwork: LabworkHeader): Try[ByteArrayOutputStream] = {
    val rows = applicants.zipWithIndex.map {
      case (a, index) =>
        List((index + 1).toString, a.campusId, a.lastname, a.firstname, a.lastModified.format(DateFormat))
    }
    val left = s"${labwork.course}\n${labwork.lecturer}"
    SheetService.createSheet(Sheet(s"Anmeldungen für ${labwork.label}", left, labwork.degree, columns, rows))()
  }
}
