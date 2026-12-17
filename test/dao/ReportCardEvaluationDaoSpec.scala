package dao

import java.util.UUID

import database._
import models._
import slick.dbio.DBIO
import slick.jdbc.PostgresProfile.api._
import slick.lifted.TableQuery

final class ReportCardEvaluationDaoSpec
    extends AbstractDaoSpec[ReportCardEvaluationTable, ReportCardEvaluationDb, ReportCardEvaluation] {

  import scala.util.Random.nextBoolean
  import scala.util.Random.nextInt

  import AbstractDaoSpec._

  protected override def name = "reportCardEvaluation"

  protected override val dbEntity: ReportCardEvaluationDb =
    ReportCardEvaluationDb(randomStudent.id, randomLabwork.id, "label", bool = true, 10)

  protected override val invalidDuplicateOfDbEntity: ReportCardEvaluationDb =
    dbEntity.copy(id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: ReportCardEvaluationDb =
    dbEntity.copy(student = UUID.randomUUID, label = "updated label")

  protected override val validUpdateOnDbEntity: ReportCardEvaluationDb =
    dbEntity.copy(bool = !dbEntity.bool, int = dbEntity.int + 1)

  protected override val dbEntities: List[ReportCardEvaluationDb] = labworks.take(4).flatMap { l =>
    students.take(10).flatMap { s =>
      (0 until 5).map(i => ReportCardEvaluationDb(s.id, l.id, i.toString, nextBoolean(), nextInt(10)))
    }
  }

  protected override val dependencies: DBIOAction[Unit, NoStream, Effect.Write] = DBIO.seq(
    TableQuery[DegreeTable].forceInsertAll(degrees),
    TableQuery[UserTable].forceInsertAll(employees ++ students),
    TableQuery[SemesterTable].forceInsertAll(semesters),
    TableQuery[CourseTable].forceInsertAll(courses),
    TableQuery[LabworkTable].forceInsertAll(labworks)
  )

  protected override val dao: ReportCardEvaluationDao = app.injector.instanceOf(classOf[ReportCardEvaluationDao])
}
