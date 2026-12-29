package service.sheet

import java.time.format.DateTimeFormatter
import java.time.LocalDate

import scala.util.Try
import scala.util.Using

import org.apache.commons.io.output.ByteArrayOutputStream
import org.apache.poi.hssf.usermodel._
import org.apache.poi.ss.usermodel.BorderStyle
import org.apache.poi.ss.usermodel.FillPatternType
import org.apache.poi.ss.usermodel.IndexedColors
import org.apache.poi.ss.util.CellRangeAddress
import org.apache.poi.ss.util.WorkbookUtil

/** `width` is the share of the page. Columns without one divide what is left. */
case class Column(title: String, width: Option[Double] = None)

case class Sheet(name: String, left: String, center: String, columns: List[Column], rows: Seq[List[String]])

object SheetService {

  val Small: Option[Double]  = Some(0.05)
  val Medium: Option[Double] = Some(0.15)

  val DateFormat: DateTimeFormatter = DateTimeFormatter.ofPattern("dd.MM.yy")

  def createSheet(sheet: Sheet)(custom: HSSFSheet => Unit = _ => ()): Try[ByteArrayOutputStream] =
    Using(new HSSFWorkbook()) { book =>
      val target = book.createSheet(WorkbookUtil.createSafeSheetName(sheet.name))
      target.getHeader.setLeft(sheet.left)
      target.getHeader.setCenter(sheet.center)
      target.getHeader.setRight(LocalDate.now.format(DateFormat))
      target.getFooter.setLeft("Generiert durch das Praktikumstool (https://praktikum.gm.fh-koeln.de)")
      target.getFooter.setRight(s"${HeaderFooter.page} / ${HeaderFooter.numPages}")

      val titleStyle = bordered(book)
      val font       = book.createFont()
      font.setBold(true)
      titleStyle.setFont(font)
      titleStyle.setFillForegroundColor(IndexedColors.GREY_25_PERCENT.index)
      titleStyle.setFillPattern(FillPatternType.SOLID_FOREGROUND)

      writeRow(target, 0, sheet.columns.map(_.title), titleStyle)
      target.setRepeatingRows(new CellRangeAddress(0, 0, 0, sheet.columns.size - 1))

      val rowStyle = bordered(book)
      sheet.rows.zipWithIndex.foreach { case (row, index) => writeRow(target, index + 1, row, rowStyle) }

      custom(target)
      applyWidth(target, sheet.columns)

      val stream = new ByteArrayOutputStream()
      book.write(stream)
      stream
    }

  private def writeRow(sheet: HSSFSheet, index: Int, values: List[String], style: HSSFCellStyle): Unit = {
    val row = sheet.createRow(index)
    values.zipWithIndex.foreach {
      case (value, column) =>
        val cell = row.createCell(column)
        cell.setCellValue(value)
        cell.setCellStyle(style)
    }
  }

  private def bordered(book: HSSFWorkbook): HSSFCellStyle = {
    val style = book.createCellStyle()
    val black = IndexedColors.BLACK.index
    style.setBorderBottom(BorderStyle.THIN)
    style.setBottomBorderColor(black)
    style.setBorderLeft(BorderStyle.THIN)
    style.setLeftBorderColor(black)
    style.setBorderRight(BorderStyle.THIN)
    style.setRightBorderColor(black)
    style.setBorderTop(BorderStyle.THIN)
    style.setTopBorderColor(black)
    style
  }

  private def applyWidth(sheet: HSSFSheet, columns: List[Column]): Unit = {
    val total     = columns.size * 16 // characters per column, determined by trial and error
    val fixed     = columns.map(_.width.map(share => (total * share).toInt))
    val remaining = (total - fixed.flatten.sum) / fixed.count(_.isEmpty)
    fixed.zipWithIndex.foreach { case (width, index) => sheet.setColumnWidth(index, width.getOrElse(remaining) * 256) }
  }
}
