package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.UniqueDbEntity
import models.UniqueEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

class AssignmentEntryTable(tag: Tag)
    extends Table[AssignmentEntryDb](tag, "ASSIGNMENT_ENTRY")
    with UniqueTable
    with LabelTable
    with LabworkIdTable {

  def index = column[Int]("INDEX")

  def duration = column[Int]("DURATION")

  override def * = (labwork, index, label, duration, lastModified, id).mapTo[AssignmentEntryDb]
}

class AssignmentEntryTypeTable(tag: Tag)
    extends Table[AssignmentEntryTypeDb](tag, "ASSIGNMENT_ENTRY_TYPE")
    with UniqueTable
    with EntryTypeTable {
  def assignmentEntry = column[UUID]("ASSIGNMENT_ENTRY")

  override def * = (assignmentEntry, entryType, id).mapTo[AssignmentEntryTypeDb]
}

case class AssignmentEntryDb(
    labwork: UUID,
    index: Int,
    label: String,
    duration: Int,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity

case class AssignmentEntryTypeDb(assignmentEntry: UUID, entryType: String, id: UUID = UUID.randomUUID)
    extends UniqueEntity
