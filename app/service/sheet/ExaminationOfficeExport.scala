package service.sheet

import java.time.format.DateTimeFormatter

import scala.util.Try

import models.Graduate
import models.GraduatesLabwork
import org.apache.commons.io.output.ByteArrayOutputStream
import org.apache.poi.hssf.usermodel.HSSFSheet
import org.apache.poi.ss.usermodel.BorderStyle
import org.apache.poi.ss.usermodel.IndexedColors
import org.apache.poi.ss.util.CellRangeAddress
import org.apache.poi.ss.util.RegionUtil

object ExaminationOfficeExport extends DefaultExportTemplate {

  def createSheet(
      graduates: Seq[Graduate],
      labwork: GraduatesLabwork,
      firstName: String,
      lastName: String
  ): Try[ByteArrayOutputStream] = {
    val header = defaultHeader(labwork.course, labwork.lecturer, labwork.degree)
    val sheet  = Sheet(labwork.degree, header, rowHeader(), content(graduates), defaultFooter())

    SheetService.createSheet(sheet) { sheet0 =>
      createClosing(sheet0, signature(firstName, lastName), sheet.rowContent.size, sheet.rowContent.head.size)
    }
  }

  private def createClosing(sheet: HSSFSheet, signature: Signature, lastRow: Int, maxCol: Int): Unit = {
    val row         = sheet.createRow(lastRow + 3)
    val mergeRegion = new CellRangeAddress(row.getRowNum, row.getRowNum, maxCol - 3, maxCol - 1)
    sheet.addMergedRegion(mergeRegion)
    val cell = row.createCell(maxCol - 3)

    RegionUtil.setBorderTop(BorderStyle.MEDIUM, mergeRegion, sheet)
    RegionUtil.setTopBorderColor(IndexedColors.BLACK.index, mergeRegion, sheet)

    cell.setCellValue(signature.text)
  }

  private def rowHeader(): RowHeader = {
    import Fraction._

    RowHeader(
      List(
        Row("#")        -> Low,
        Row("Nachname") -> AutoFit,
        Row("Vorname")  -> AutoFit,
        Row("MatNr.")   -> Medium,
        Row("Datum")    -> Medium
      ),
      IndexedColors.GREY_25_PERCENT,
      repeating = true
    )
  }

  private def content(graduates: Seq[Graduate]): List[List[Row]] =
    graduates.iterator.zipWithIndex.map {
      case (graduate, index) =>
        List(
          Row((index + 1).toString),
          Row(graduate.lastname),
          Row(graduate.firstname),
          Row(graduate.registrationId.dropRight(2)),
          Row(graduate.lastModified.format(DateTimeFormatter.ofPattern("dd.MM.yy"))),
        )
    }.toList

  private def signature(firstName: String, lastName: String): Signature =
    Signature(s"Für die Richtigkeit der Angaben: ${firstName.charAt(0)}. ${lastName}")
}
