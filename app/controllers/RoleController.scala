package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import dao.RoleDao
import database.RoleDb
import database.RoleTable
import models._
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseManager
import security.SecurityActionChain

@Singleton
final class RoleController @Inject() (
    cc: ControllerComponents,
    val abstractDao: RoleDao,
    val securedAction: SecurityActionChain
) extends AbstractQueryController[RoleTable, RoleDb, Role](cc) {

  import scala.concurrent.ExecutionContext.Implicits.global

  protected implicit override val writes: Writes[Role] = Role.writes

  def allFrom(course: UUID) =
    restrictedContext(course)(GetAll).asyncAction(_ => abstractDao.get(List(RoleDao.courseRelated)).jsonResult)

  protected override def restrictedContext(restrictionId: UUID): PartialFunction[Rule, SecureContext] = {
    case GetAll => SecureBlock(restrictionId, List(CourseManager))
  }
}
