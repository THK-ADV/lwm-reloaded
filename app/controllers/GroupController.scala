package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure
import scala.util.Try

import controllers.helper.GroupingStrategyAttributeFilter
import dao._
import dao.helper.TableFilter
import dao.helper.TableFilter.labworkFilter
import database.GroupDb
import database.GroupTable
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.LWMRole.God
import models._
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.SecurityActionChain
import service._
import service.sheet.FileStreamResult
import service.sheet.GroupMemberExport

object GroupController {
  lazy val labworkAttribute = "labwork"
  lazy val studentAttribute = "student"
  lazy val labelAttribute   = "label"
}

@Singleton
final class GroupController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: GroupDao,
    val labworkApplicationDao: LabworkApplicationDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractCRUDController[GroupProtocol, GroupTable, GroupDb, GroupLike](cc)
    with GroupingStrategyAttributeFilter
    with FileStreamResult {

  import GroupController._
  import dao.GroupDao._

  protected implicit override val writes: Writes[GroupLike] = GroupLike.writes

  protected implicit override val reads: Reads[GroupProtocol] = GroupProtocol.reads

  def allFrom(course: String, labwork: String) =
    restrictedContext(course)(GetAll).asyncAction { request =>
      all(NonSecureBlock)(request.appending(labworkAttribute -> Seq(labwork)))
    }

  def preview(course: String, labwork: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      (for {
        labworkId    <- Future.fromTry(labwork.uuid)
        applications <- labworkApplicationDao.get(List(TableFilter.labworkFilter(labworkId)), atomic = false)
        apps = applications.map(_.asInstanceOf[LabworkApplication]).toVector
        groupingStrategy <- Future.fromTry(extractGroupingStrategy(request.queryString))
        groups = GroupService.groupApplicantsBy(groupingStrategy)(apps, labworkId)
      } yield groups).jsonResult
    }

  def renderGroupSheet(course: String, labwork: String) =
    restrictedContext(course)(GetAll).asyncAction { implicit request =>
      import utils.Ops.whenNonEmpty

      for {
        labworkId <- labwork.uuidF
        groups    <- whenNonEmpty(abstractDao.get(List(labworkFilter(labworkId))))(() => "no applications found")
        atoms = groups.map(_.asInstanceOf[GroupAtom]).toList
        sheet = GroupMemberExport.createSheet(atoms, atoms.head.labwork)
      } yield toResult(sheet)
    }

  protected override def toDbModel(protocol: GroupProtocol, existingId: Option[UUID]): GroupDb = ???

  protected override def makeTableFilter(attribute: String, value: String): Try[TableFilterPredicate] =
    (attribute, value) match {
      case (`labworkAttribute`, l) => l.makeLabworkFilter
      case (`studentAttribute`, s) => s.uuid.map(studentFilter)
      case (`labelAttribute`, l)   => l.makeLabelEqualsFilter
      case _                       => Failure(new Throwable(s"Unknown attribute $attribute"))
    }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Create => SecureBlock(restrictionId, List(CourseManager))
    case GetAll => SecureBlock(restrictionId, List(CourseManager, CourseEmployee))
    case _      => PartialSecureBlock(List(God))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()
}
