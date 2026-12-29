package models.helper

import java.time.LocalDateTime

case class Applicant(campusId: String, lastname: String, firstname: String, lastModified: LocalDateTime)

case class GroupMember(group: String, campusId: String, lastname: String, firstname: String, email: String)
