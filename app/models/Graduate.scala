package models

import java.time.LocalDateTime

case class Graduate(lastname: String, firstname: String, registrationId: String, lastModified: LocalDateTime)

case class GraduatesLabwork(course: String, lecturer: String, degree: String)
