package models

import java.time.LocalDateTime

/** A student who passed a labwork. */
case class Graduate(lastname: String, firstname: String, registrationId: String, lastModified: LocalDateTime)

/** What the examination office needs to know about the labwork of the graduates. */
case class GraduatesLabwork(course: String, lecturer: String, degree: String)
