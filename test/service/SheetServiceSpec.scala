package service

import java.time.format.DateTimeFormatter
import java.time.LocalDate

import scala.util.Using

import base.TestBaseDefinition
import org.apache.poi.hssf.usermodel.HSSFWorkbook
import org.apache.poi.ss.usermodel.IndexedColors
import org.scalatest.wordspec.AnyWordSpec
import service.sheet._

class SheetServiceSpec extends AnyWordSpec with TestBaseDefinition {

  "A SheetServiceSpec" should {

    "create rows" in {
      import Fraction._
      val now         = LocalDate.now.format(DateTimeFormatter.ofPattern("dd.MM.yy"))
      val sheetHeader = SheetHeader("AP2\nKohls", "Medieninformatik", now)

      def col(i: Int) =
        List(
          Row(i.toString),
          Row("DobryninDobryninDobryninDobryninDobrynin"),
          Row("AlexAlexAlexAlexAlexAlex"),
          Row("88888888"),
          Row(now),
        )

      val rowHeader = RowHeader(
        List(
          Row("#1")       -> Low,
          Row("Nachname") -> AutoFit,
          Row("Vorname")  -> AutoFit,
          Row("MatNr.")   -> Medium,
          Row("Datum")    -> Medium
        ),
        IndexedColors.GREY_25_PERCENT,
        repeating = true
      )
      val cols = (0 until 100).map(col).toList

      val footer = SheetFooter("Generiert durch das Praktikumstool (praktikum.gm.fh-koeln.de)", true)

      val sheet = Sheet("A", sheetHeader, rowHeader, cols, footer)
      val res   = SheetService.createSheet(sheet)(_ => ())

      Using.resource(new HSSFWorkbook(res.success.value.toInputStream)) { book =>
        val data = book.getSheet(sheet.name)
        data.getLastRowNum shouldBe cols.size
        data.getRow(data.getLastRowNum).getCell(0).getStringCellValue shouldBe cols.last.head.value
      }
    }
  }
}
