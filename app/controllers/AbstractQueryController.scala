package controllers

import java.util.UUID

import scala.concurrent.Future
import scala.util.Failure
import scala.util.Success
import scala.util.Try

import controllers.helper._
import dao.helper.TableFilter
import dao.AbstractDao
import database._
import models.UniqueDbEntity
import models.UniqueEntity
import play.api.libs.json._
import play.api.mvc._
import slick.jdbc.PostgresProfile.api._
import slick.lifted.Rep

abstract class AbstractQueryController[T <: Table[
  DbModel
] & UniqueTable, DbModel <: UniqueDbEntity, LwmModel <: UniqueEntity](cc: ControllerComponents)
    extends AbstractController(cc)
    with Secured
    with SecureControllerContext
    with ResultOps
    with AttributeFilter
    with RequestOps
    with TableFilter[T]
    with JsonParser {

  import scala.concurrent.ExecutionContext.Implicits.global

  protected implicit def writes: Writes[LwmModel]

  protected def abstractDao: AbstractDao[T, DbModel, LwmModel]

  protected def makeTableFilter(attribute: String, value: String): Try[TableFilterPredicate] =
    Failure(new Throwable(s"no filter for $attribute and $value"))

  protected final def responseModel(id: UUID, model: => LwmModel)(
      implicit request: Request[AnyContent]
  ): Future[LwmModel] =
    if (isAtomic(default = false)) abstractDao.getSingle(id).filter(_.isDefined).map(_.get)
    else Future.successful(model)

  def all(secureContext: SecureContext = contextFrom(GetAll)) =
    secureContext.asyncAction { implicit request =>
      allWithFilter { (filter, defaults) =>
        abstractDao.get(filter, defaults.atomic, defaults.valid, defaults.lastModified).jsonResult
      }
    }

  def count(secureContext: SecureContext = contextFrom(GetAll)) =
    secureContext.asyncAction { implicit request =>
      allWithFilter { (filter, defaults) =>
        abstractDao.count(filter, defaults.valid, defaults.lastModified).jsonResult
      }
    }

  protected def allWithFilter(
      f: (List[TableFilterPredicate], DefaultAttributes) => Future[Result]
  )(implicit request: Request[AnyContent]): Future[Result] = {
    val (queryString, defaults) = extractAttributes(request.queryString)
    val filters                 = Try {
      queryString.iterator.collect {
        case (attribute, values) if values.nonEmpty => makeTableFilter(attribute, values.head).get
      }.toList
    }
    Future.fromTry(filters).flatMap(f(_, defaults))
  }

  def get(id: String, secureContext: SecureContext = contextFrom(Get)) =
    secureContext.asyncAction { implicit request =>
      val atomic = isAtomic(default = true)

      (for {
        uuid  <- id.uuidF
        model <- abstractDao.getSingle(uuid, atomic)
      } yield model).jsonResult(id)
    }

  protected implicit class AbstractTableFilter(string: String) {

    import dao.helper.TableFilter._

    def uuid: Try[UUID] = Try(UUID.fromString(string))

    def uuidF: Future[UUID] = Future.fromTry(string.uuid)

    def boolean: Try[Boolean] = Try(string.toBoolean)

    def int: Try[Int] = Try(string.toInt)

    def makeCourseFilter[A <: LabworkIdTable]: Try[A => Rep[Boolean]] = string.uuid.map(courseFilter)

    def makeLabworkFilter[A <: LabworkIdTable]: Try[A => Rep[Boolean]] = string.uuid.map(labworkFilter)

    def makeLabelEqualsFilter[A <: LabelTable]: Try[A => Rep[Boolean]] = Success(labelFilterEquals(string))

    def makeAbbrevFilter[A <: AbbreviationTable]: Try[A => Rep[Boolean]] = Success(abbreviationFilter(string))

    def makeUserFilter[A <: UserIdTable]: Try[A => Rep[Boolean]] = string.uuid.map(userFilter)

    def makeRoomFilter[A <: RoomIdTable]: Try[A => Rep[Boolean]] = string.uuid.map(roomFilter)

    def makeEntryTypeFilter[A <: EntryTypeTable]: Try[A => Rep[Boolean]] = Success(entryTypeFilter(string))

    def makeReportCardEntryFilter[A <: ReportCardEntryIdTable]: Try[A => Rep[Boolean]] =
      string.uuid.map(reportCardEntryFilter)

    def makeUserByReportCardEntryFilter[A <: ReportCardEntryIdTable]: Try[A => Rep[Boolean]] =
      string.uuid.map(userByReportCardEntryFilter)

    def makeLabworkByReportCardEntryFilter[A <: ReportCardEntryIdTable]: Try[A => Rep[Boolean]] =
      string.uuid.map(labworkByReportCardEntryFilter)

    def makeCourseByReportCardEntryFilter[A <: ReportCardEntryIdTable]: Try[A => Rep[Boolean]] =
      string.uuid.map(courseByReportCardEntryFilter)

    def makeRoomByReportCardEntryFilter[A <: ReportCardEntryIdTable]: Try[A => Rep[Boolean]] =
      string.uuid.map(roomByReportCardEntryFilter)

    def makeGroupFilter[A <: GroupIdTable]: Try[A => Rep[Boolean]] = string.uuid.map(groupFilter)
  }

}
