package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.TableFilter.abbreviationFilter
import database.DegreeDb
import database.DegreeTable
import models.Degree
import slick.jdbc.PostgresProfile.api._

trait DegreeDao extends AbstractDao[DegreeTable, DegreeDb, Degree] {

  override val tableQuery: TableQuery[DegreeTable] = TableQuery[DegreeTable]

  private lazy val campusDegreeQuery = tableQuery
    .map(d => (Case.If(d.label.toLowerCase === "sonstiges").Then("sonstiges").Else(d.abbreviation.toLowerCase), d.id))
    .result

  /** A small catalogue shared by all users of a batch sync. */
  def campusDegrees(): Future[Map[String, UUID]] =
    db.run(campusDegreeQuery).map(_.toMap)

  protected override def shouldUpdate(existing: DegreeDb, toUpdate: DegreeDb): Boolean =
    existing.abbreviation == toUpdate.abbreviation

  protected override def existsQuery(entity: DegreeDb): Query[DegreeTable, DegreeDb, Seq] =
    filterBy(List(abbreviationFilter(entity.abbreviation)))
}

final class DegreeDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext) extends DegreeDao
