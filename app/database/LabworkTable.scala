package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.Labwork
import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

class LabworkTable(tag: Tag)
    extends Table[LabworkDb](tag, "LABWORK")
    with UniqueTable
    with LabelTable
    with DescriptionTable {
  def semester = column[UUID]("SEMESTER")

  def course = column[UUID]("COURSE")

  def degree = column[UUID]("DEGREE")

  def subscribable = column[Boolean]("SUBSCRIBABLE")

  def published = column[Boolean]("PUBLISHED")

  def semesterFk = foreignKey("SEMESTERS_fkey", semester, TableQuery[SemesterTable])(_.id)

  def courseFk = foreignKey("COURSES_fkey", course, TableQuery[CourseTable])(_.id)

  def degreeFk = foreignKey("DEGREES_fkey", degree, TableQuery[DegreeTable])(_.id)

  override def * =
    (label, description, semester, course, degree, subscribable, published, lastModified, invalidated, id)
      .mapTo[LabworkDb]
}

case class LabworkDb(
    label: String,
    description: String,
    semester: UUID,
    course: UUID,
    degree: UUID,
    subscribable: Boolean = false,
    published: Boolean = false,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    invalidated: Option[Timestamp] = None,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity {
  override def toUniqueEntity: Labwork =
    Labwork(label, description, semester, course, degree, subscribable, published, id)
}
