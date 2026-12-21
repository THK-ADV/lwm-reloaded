package dao

import java.sql.Date
import java.sql.Time
import java.time.LocalDate
import java.util.UUID

import database._
import models._
import slick.dbio.Effect.Write

final class AbstractReportCardEntryDaoSpec
    extends AbstractExpandableDaoSpec[ReportCardEntryTable, ReportCardEntryDb, ReportCardEntry] {

  import scala.concurrent.ExecutionContext.Implicits.global

  import AbstractDaoSpec._
  import slick.jdbc.PostgresProfile.api._
  import utils.date.DateTimeOps._

  private lazy val privateLabs     = populateLabworks(20)(semesters, courses, degrees)
  private lazy val privateStudents = populateStudents(100, prefix = "extra-")(degrees)

  protected override def name: String = "reportCardEntry"

  protected override val dbEntity: ReportCardEntryDb =
    ReportCardEntryDb(
      students.head.id,
      labworks.head.id,
      "label",
      Date.valueOf("1990-05-02"),
      Time.valueOf("17:00:00"),
      Time.valueOf("18:00:00"),
      rooms.head.id,
      Set.empty,
      1
    )

  protected override val invalidDuplicateOfDbEntity: ReportCardEntryDb =
    dbEntity.copy(date = LocalDate.now.minusDays(1).sqlDate, id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: ReportCardEntryDb =
    dbEntity.copy(assignmentIndex = dbEntity.assignmentIndex + 1)

  protected override val validUpdateOnDbEntity: ReportCardEntryDb =
    dbEntity.copy(date = Date.valueOf("1990-06-02"), start = Time.valueOf("16:00:00"))

  protected override val dbEntities: List[ReportCardEntryDb] = reportCardEntries

  protected override val dependencies: DBIOAction[Unit, NoStream, Write] = DBIO.seq(
    TableQuery[DegreeTable].forceInsertAll(degrees),
    TableQuery[UserTable].forceInsertAll(employees ++ students ++ privateStudents),
    TableQuery[SemesterTable].forceInsertAll(semesters),
    TableQuery[CourseTable].forceInsertAll(courses),
    TableQuery[LabworkTable].forceInsertAll(labworks ++ privateLabs),
    TableQuery[RoomTable].forceInsertAll(rooms)
  )

  protected override val toAdd: List[ReportCardEntryDb] = populateReportCardEntries(10, 8)(privateLabs, privateStudents)

  protected override val numberOfUpdates: Int = 10

  protected override val numberOfDeletions: Int = 20

  protected override def update(toUpdate: List[ReportCardEntryDb]): List[ReportCardEntryDb] = {
    toUpdate.map(r =>
      r.copy(label = "updated", date = r.date.localDate.plusDays(1).sqlDate, room = takeOneOf(rooms).id)
    )
  }

  protected override def expanderSpecs(
      dbModel: ReportCardEntryDb,
      isDefined: Boolean
  ): DBIOAction[Unit, NoStream, Effect.Read] =
    DBIO.seq(
      dao.entryTypeQuery.filter(_.reportCardEntry === dbModel.id).result.map { entryTypes =>
        entryTypes.toSet shouldBe (if (isDefined) dbModel.entryTypes else Set.empty)
      }
    )

  protected override val dao: ReportCardEntryDao = app.injector.instanceOf(classOf[ReportCardEntryDao])
}
