package dao

import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.TableFilter
import database.helper.LdapUserStatus
import database.helper.LdapUserStatus._
import database.RoleDb
import database.RoleTable
import models._
import security.LWMRole
import security.LWMRole._
import slick.dbio.Effect
import slick.jdbc.PostgresProfile.api._

object RoleDao extends TableFilter[RoleTable] {
  def courseRelated: TableFilterPredicate = _.label.inSet(LWMRole.courseRelated.map(_.label))
}

trait RoleDao extends AbstractDao[RoleTable, RoleDb, Role] {

  import dao.helper.TableFilter.labelFilterEquals

  override val tableQuery: TableQuery[RoleTable] = TableQuery[RoleTable]

  protected override def shouldUpdate(existing: RoleDb, toUpdate: RoleDb): Boolean = false

  protected override def existsQuery(entity: RoleDb): Query[RoleTable, RoleDb, Seq] = {
    filterBy(List(labelFilterEquals(entity.label)))
  }

  protected override def toAtomic(query: Query[RoleTable, RoleDb, Seq]): Future[Seq[Role]] = toUniqueEntity(query)

  protected override def toUniqueEntity(query: Query[RoleTable, RoleDb, Seq]): Future[Seq[Role]] = {
    db.run(query.result.map(_.map(_.toUniqueEntity)))
  }

  def byUserStatusQuery(status: LdapUserStatus): DBIOAction[Option[RoleDb], NoStream, Effect.Read] = {
    byRoleLabelQuery(roleOf(status).label)
  }

  def byRoleLabelQuery(label: String): DBIOAction[Option[RoleDb], NoStream, Effect.Read] = {
    filterValidOnly(_.label === label).take(1).result.headOption
  }

  private def roleOf(status: LdapUserStatus): BasicRole =
    status match {
      case EmployeeStatus | LecturerStatus => EmployeeRole
      case StudentStatus                   => StudentRole
    }
}

final class RoleDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext) extends RoleDao
