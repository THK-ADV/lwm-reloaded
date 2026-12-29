package service.sheet

import scala.util.Try

import models.Graduate
import models.GraduatesLabwork
import org.apache.commons.io.output.ByteArrayOutputStream
import org.apache.poi.hssf.usermodel.HSSFSheet
import org.apache.poi.ss.usermodel.BorderStyle
import org.apache.poi.ss.usermodel.IndexedColors
import org.apache.poi.ss.util.CellRangeAddress
import org.apache.poi.ss.util.RegionUtil
import service.sheet.SheetService._

object ExaminationOfficeExport {

  private val columns = List(
    Column("#", Small),
    Column("Nachname"),
    Column("Vorname"),
    Column("MatNr.", Medium),
    Column("Datum", Medium)
  )

  def createSheet(
      graduates: Seq[Graduate],
      labwork: GraduatesLabwork,
      firstName: String,
      lastName: String
  ): Try[ByteArrayOutputStream] = {
    val rows = graduates.zipWithIndex.map {
      case (g, index) =>
        List((index + 1).toString, g.lastname, g.firstname, g.registrationId, g.lastModified.format(DateFormat))
    }
    val left = s"${labwork.course}\n${labwork.lecturer}"
    SheetService.createSheet(Sheet(labwork.degree, left, labwork.degree, columns, rows)) {
      sign(_, rows.size + 3, s"Für die Richtigkeit der Angaben: ${firstName.charAt(0)}. $lastName")
    }
  }

  private def sign(sheet: HSSFSheet, rowIndex: Int, signature: String): Unit = {
    val region = new CellRangeAddress(rowIndex, rowIndex, columns.size - 3, columns.size - 1)
    sheet.createRow(rowIndex).createCell(columns.size - 3).setCellValue(signature)
    sheet.addMergedRegion(region)
    RegionUtil.setBorderTop(BorderStyle.MEDIUM, region, sheet)
    RegionUtil.setTopBorderColor(IndexedColors.BLACK.index, region, sheet)
  }
}
