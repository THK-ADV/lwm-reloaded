package models

import java.time.LocalDateTime
import java.util.UUID

case class ReportCardEvaluation(
    student: UUID,
    labwork: UUID,
    label: String,
    bool: Boolean,
    int: Int,
    lastModified: LocalDateTime,
    id: UUID = UUID.randomUUID
) extends UniqueEntity

/** A student who passed all evaluations of a labwork. */
case class Graduate(lastname: String, firstname: String, registrationId: String, lastModified: LocalDateTime)

/** What the examination office needs to know about the labwork of the graduates. */
case class GraduatesLabwork(course: String, lecturer: String, degree: String)
