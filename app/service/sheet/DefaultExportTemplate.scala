package service.sheet

import java.time.format.DateTimeFormatter
import java.time.LocalDate

import models.LabworkAtom

trait DefaultExportTemplate {

  def defaultFooter(): SheetFooter =
    SheetFooter("Generiert durch das Praktikumstool (https://praktikum.gm.fh-koeln.de)", showPageNumbers = true)

  def defaultHeader(labwork: LabworkAtom): SheetHeader =
    defaultHeader(
      labwork.course.label,
      s"${labwork.course.lecturer.firstname} ${labwork.course.lecturer.lastname}",
      labwork.degree.label
    )

  def defaultHeader(course: String, lecturer: String, degree: String): SheetHeader =
    SheetHeader(s"$course\n$lecturer", degree, LocalDate.now.format(DateTimeFormatter.ofPattern("dd.MM.yy")))
}
