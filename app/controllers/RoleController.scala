package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.util.Failure
import scala.util.Success
import scala.util.Try

import dao.AuthorityDao
import dao.RoleDao
import database.RoleDb
import database.RoleTable
import models._
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseManager
import security.SecurityActionChain

object RoleController {
  lazy val labelAttribute     = "label"
  lazy val selectAttribute    = "select"
  lazy val courseRelatedValue = "courseRelated"
}

@Singleton
final class RoleController @Inject() (
    cc: ControllerComponents,
    val abstractDao: RoleDao,
    val authorityDao: AuthorityDao,
    val securedAction: SecurityActionChain
) extends AbstractCRUDController[Role, RoleTable, RoleDb, Role](cc) {

  import RoleController._

  protected implicit override val writes: Writes[Role] = Role.writes

  protected implicit override val reads: Reads[Role] = Role.reads

  protected override def makeTableFilter(attribute: String, value: String): Try[TableFilterPredicate] =
    (attribute, value) match {
      case (`labelAttribute`, l)                     => l.makeLabelEqualsFilter
      case (`selectAttribute`, `courseRelatedValue`) => Success(RoleDao.courseRelated)
      case (`selectAttribute`, other)                =>
        Failure(new Throwable(s"Value of [$selectAttribute] must be [$courseRelatedValue], but was $other"))
      case _ =>
        Failure(new Throwable(s"Unknown attribute $attribute"))
    }

  protected override def toDbModel(protocol: Role, existingId: Option[UUID]): RoleDb = ???

  def allFrom(course: String) =
    restrictedContext(course)(GetAll).asyncAction { request =>
      all(NonSecureBlock)(request)
    }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] =
    forbiddenAction()

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case GetAll => SecureBlock(restrictionId, List(CourseManager))
  }
}
