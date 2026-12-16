package dao.helper

import java.util.UUID

import scala.concurrent.Future

import dao.helper.TableFilter.labworkFilter
import dao.AbstractDao
import database.LabworkIdTable
import database.UniqueTable
import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._

trait CrossInvalidated[T <: Table[DbModel] & UniqueTable & LabworkIdTable, DbModel <: UniqueDbEntity] {
  self: AbstractDao[T, DbModel, ?] =>

  def invalidateByLabwork(labwork: UUID): Future[List[DbModel]] = {
    val action = for {
      found <- filterValidOnly(labworkFilter(labwork)).result
      _     <- invalidateRows(found)
    } yield found.toList

    db.run(action.transactionally)
  }
}
