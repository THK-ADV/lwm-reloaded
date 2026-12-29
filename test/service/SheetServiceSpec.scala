package service

import scala.util.Using

import base.TestBaseDefinition
import org.apache.poi.hssf.usermodel.HSSFWorkbook
import org.scalatest.wordspec.AnyWordSpec
import service.sheet._
import service.sheet.SheetService._

class SheetServiceSpec extends AnyWordSpec with TestBaseDefinition {

  "A SheetServiceSpec" should {

    "create rows" in {
      val columns = List(Column("#1", Small), Column("Nachname"), Column("MatNr.", Medium))
      val rows    = (0 until 100).map(i => List(i.toString, "DobryninDobryninDobryninDobryninDobrynin", "88888888"))
      val res     = SheetService.createSheet(Sheet("A", "AP2\nKohls", "Medieninformatik", columns, rows))()

      Using.resource(new HSSFWorkbook(res.success.value.toInputStream)) { book =>
        val data = book.getSheet("A")
        data.getLastRowNum shouldBe rows.size
        data.getRow(data.getLastRowNum).getCell(0).getStringCellValue shouldBe rows.last.head
      }
    }

    "accept labwork names with characters Excel forbids" in {
      val res = SheetService.createSheet(Sheet("Gruppen für AP1 / Mi [A]", "", "", List(Column("#")), Nil))()

      Using.resource(new HSSFWorkbook(res.success.value.toInputStream))(
        _.getSheetName(0) shouldBe "Gruppen für AP1   Mi  A "
      )
    }
  }
}
