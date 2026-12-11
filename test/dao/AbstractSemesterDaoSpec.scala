package dao

import java.time.LocalDate
import java.util.UUID

import database.SemesterDb
import database.SemesterTable
import models.Semester
import play.api.inject.guice.GuiceableModule
import slick.dbio.Effect.Write
import slick.jdbc.PostgresProfile.api._

final class AbstractSemesterDaoSpec extends AbstractDaoSpec[SemesterTable, SemesterDb, Semester] {

  import AbstractDaoSpec._
  import utils.date.DateTimeOps._

  protected override def name: String = "semester"

  protected override val dbEntity: SemesterDb = SemesterDb(
    "label",
    "abbrev",
    LocalDate.parse("2017-01-01").sqlDate,
    LocalDate.parse("2017-01-02").sqlDate,
    LocalDate.parse("2017-01-03").sqlDate
  )

  protected override val invalidDuplicateOfDbEntity: SemesterDb = {
    dbEntity.copy(id = UUID.randomUUID)
  }

  protected override val invalidUpdateOfDbEntity: SemesterDb = {
    dbEntity.copy(label = "updated", start = LocalDate.now.sqlDate)
  }

  protected override val validUpdateOnDbEntity: SemesterDb = {
    dbEntity.copy(abbreviation = "updated", examStart = LocalDate.now.sqlDate)
  }

  protected override val dbEntities: List[SemesterDb] = semesters

  protected override val dependencies: DBIOAction[Unit, NoStream, Write] = DBIO.seq()

  protected override val lwmAtom: Semester = dbEntity.toUniqueEntity

  protected override val dao: SemesterDao = app.injector.instanceOf(classOf[SemesterDao])

  protected override def bindings: Seq[GuiceableModule] = Seq.empty
}
