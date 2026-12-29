package service.sheet

import scala.util.Try

import models.helper.GroupMember
import org.apache.commons.io.output.ByteArrayOutputStream
import service.sheet.SheetService._

object GroupMemberExport {

  private val columns = List(
    Column("Gruppe", Medium),
    Column("CampusID", Medium),
    Column("Nachname"),
    Column("Vorname"),
    Column("Email")
  )

  def createSheet(members: Seq[GroupMember], labwork: String): Try[ByteArrayOutputStream] = {
    val rows = members.map(m => List(m.group, m.campusId, m.lastname, m.firstname, m.email))
    SheetService.createSheet(Sheet(s"Gruppen für $labwork", "", "", columns, rows))()
  }
}
