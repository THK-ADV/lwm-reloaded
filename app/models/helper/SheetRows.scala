package models.helper

import java.time.LocalDateTime

/** Row of the applicant sheet. */
case class Applicant(campusId: String, lastname: String, firstname: String, lastModified: LocalDateTime)

/** Row of the group sheet. */
case class GroupMember(group: String, campusId: String, lastname: String, firstname: String, email: String)
