package service.sheet

import java.time.format.DateTimeFormatter
import java.time.LocalDate

trait DefaultExportTemplate {

  def defaultFooter(): SheetFooter =
    SheetFooter("Generiert durch das Praktikumstool (https://praktikum.gm.fh-koeln.de)", showPageNumbers = true)

  def defaultHeader(course: String, lecturer: String, degree: String): SheetHeader =
    SheetHeader(s"$course\n$lecturer", degree, LocalDate.now.format(DateTimeFormatter.ofPattern("dd.MM.yy")))
}
