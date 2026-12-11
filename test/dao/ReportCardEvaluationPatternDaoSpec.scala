package dao

import java.util.UUID

import database._
import models.ReportCardEvaluationPattern
import play.api.inject.guice.GuiceableModule
import slick.dbio.DBIO
import slick.jdbc.PostgresProfile.api._
import slick.lifted.TableQuery

final class ReportCardEvaluationPatternDaoSpec
    extends AbstractDaoSpec[
      ReportCardEvaluationPatternTable,
      ReportCardEvaluationPatternDb,
      ReportCardEvaluationPattern
    ] {

  import AbstractDaoSpec._

  protected override def name: String = "reportCardEvaluationPattern"

  protected override val dbEntity: ReportCardEvaluationPatternDb = reportCardEvaluationpatterns.head

  protected override val invalidDuplicateOfDbEntity: ReportCardEvaluationPatternDb = dbEntity.copy(id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: ReportCardEvaluationPatternDb =
    dbEntity.copy(entryType = "entryType", labwork = UUID.randomUUID)

  protected override val validUpdateOnDbEntity: ReportCardEvaluationPatternDb = dbEntity.copy(min = dbEntity.min + 1)

  protected override val dbEntities: List[ReportCardEvaluationPatternDb] = reportCardEvaluationpatterns.tail

  protected override val lwmAtom: ReportCardEvaluationPattern = dbEntity.toUniqueEntity

  protected override val dependencies = DBIO.seq(
    TableQuery[DegreeTable].forceInsertAll(degrees),
    TableQuery[UserTable].forceInsertAll(employees),
    TableQuery[SemesterTable].forceInsertAll(semesters),
    TableQuery[CourseTable].forceInsertAll(courses),
    TableQuery[LabworkTable].forceInsertAll(labworks)
  )

  protected override val dao: ReportCardEvaluationPatternDao =
    app.injector.instanceOf(classOf[ReportCardEvaluationPatternDao])

  protected override def bindings: Seq[GuiceableModule] = Seq.empty
}
