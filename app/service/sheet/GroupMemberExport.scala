package service.sheet

import java.time.format.DateTimeFormatter
import java.time.LocalDate

import scala.util.Try

import models.helper.GroupMember
import org.apache.commons.io.output.ByteArrayOutputStream
import org.apache.poi.ss.usermodel.IndexedColors

object GroupMemberExport extends DefaultExportTemplate {

  def createSheet(members: Seq[GroupMember], labwork: String): Try[ByteArrayOutputStream] = {
    val sheet = Sheet(s"Gruppen für $labwork", header(), rowHeader(), content(members), defaultFooter())
    SheetService.createSheet(sheet)(_ => ())
  }

  private def header(): SheetHeader =
    SheetHeader(
      "",
      "",
      LocalDate.now.format(DateTimeFormatter.ofPattern("dd.MM.yy"))
    )

  private def rowHeader(): RowHeader = {
    import Fraction._

    RowHeader(
      List(
        Row("Gruppe")   -> Medium,
        Row("GMID")     -> Medium,
        Row("Nachname") -> AutoFit,
        Row("Vorname")  -> AutoFit,
        Row("Email")    -> AutoFit
      ),
      IndexedColors.GREY_25_PERCENT,
      repeating = true
    )
  }

  private def content(members: Seq[GroupMember]): List[List[Row]] =
    members.iterator
      .map(m => List(Row(m.group), Row(m.systemId), Row(m.lastname), Row(m.firstname), Row(m.email)))
      .toList
}
