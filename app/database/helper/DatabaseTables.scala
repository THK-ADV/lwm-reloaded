package database.helper

import database._
import slick.jdbc.JdbcProfile

trait DatabaseTables {

  implicit val profile: JdbcProfile

  import profile.api._

  protected def tables =
    List(
      TableQuery[RoleTable],
      TableQuery[DegreeTable],
      TableQuery[UserTable],
      TableQuery[SemesterTable],
      TableQuery[CourseTable],
      TableQuery[AuthorityTable],
      TableQuery[LabworkTable],
      TableQuery[LabworkApplicationTable],
      TableQuery[LabworkApplicationFriendTable],
      TableQuery[RoomTable],
      TableQuery[AssignmentEntryTable],
      TableQuery[AssignmentEntryTypeTable],
      TableQuery[BlacklistTable],
      TableQuery[TimetableTable],
      TableQuery[TimetableBlacklistTable],
      TableQuery[TimetableEntryTable],
      TableQuery[TimetableEntrySupervisorTable],
      TableQuery[ReportCardEntryTable],
      TableQuery[AnnotationTable],
      TableQuery[ReportCardRescheduledTable],
      TableQuery[ReportCardEntryTypeTable],
      TableQuery[ReportCardEvaluationTable],
      TableQuery[ReportCardEvaluationPatternTable],
      TableQuery[GroupTable],
      TableQuery[GroupMembershipTable],
      TableQuery[ScheduleEntryTable],
      TableQuery[ScheduleEntrySupervisorTable]
    )

  protected def createAction(): DBIOAction[Unit, NoStream, Effect.Schema] = DBIO.seq(tables.map(_.schema.create)*)

  protected def dropAction(): DBIOAction[Unit, NoStream, Effect.Schema] = DBIO.seq(tables.reverse.map(_.schema.drop)*)
}
