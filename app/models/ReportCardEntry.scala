package models



case class ReportCardSummary(
    campusId: String,
    lastname: String,
    firstname: String,
    registrationId: String,
    attendances: Int,
    certificates: Int,
    bonus: Int
)
