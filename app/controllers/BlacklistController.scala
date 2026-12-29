package controllers

import java.time.LocalDate
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper._
import controllers.BlacklistController.BlacklistRangeCreationRequest
import dao.helper.TableFilter
import dao.BlacklistDao
import database.BlacklistDb
import database.BlacklistTable
import models.BlacklistProtocol
import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.mvc.AbstractController
import play.api.mvc.AnyContent
import play.api.mvc.ControllerComponents
import play.api.mvc.Request
import security.LWMRole.Admin
import security.LWMRole.EmployeeRole
import security.SecurityActionChain
import service.BlacklistApiService
import service.BlacklistService
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeJsonFormatter.readLocalDate
import utils.date.DateTimeOps.LocalDateConverter
import utils.date.DateTimeOps.LocalTimeConverter
import utils.date.DateTimeOps.StringConverter
import utils.Ops.unwrapTrys

object BlacklistController {
  case class BlacklistRangeCreationRequest(label: String, start: LocalDate, end: LocalDate)

  implicit val reads: Reads[BlacklistRangeCreationRequest] = Json.reads[BlacklistRangeCreationRequest]
}

@Singleton
final class BlacklistController @Inject() (
    cc: ControllerComponents,
    blacklistDao: BlacklistDao,
    blacklistService: BlacklistApiService,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with JsonParser {

  def all(global: Option[Boolean], since: Option[String], until: Option[String]) =
    contextFrom(GetAll).asyncAction { _ =>
      def date(value: Option[String]) = value.map(_.localDate.get.sqlDate)

      blacklistDao
        .get(
          List[Option[BlacklistTable => Rep[Boolean]]](
            global.map(BlacklistDao.globalFilter),
            date(since).map(TableFilter.sinceFilter),
            date(until).map(TableFilter.untilFilter)
          ).flatten
        )
        .jsonResult
    }

  def get(id: UUID) = contextFrom(Get).asyncAction(_ => blacklistDao.getSingle(id).jsonResult(id.toString))

  def create() =
    contextFrom(Create).asyncAction(
      blacklist(_, UUID.randomUUID).flatMap(blacklistDao.create).map(_.toUniqueEntity).created
    )

  def update(id: UUID) =
    contextFrom(Update).asyncAction(blacklist(_, id).flatMap(blacklistDao.update).map(_.toUniqueEntity).jsonResult)

  def delete(id: UUID) =
    contextFrom(Delete).asyncAction(_ => blacklistDao.delete(id).map(_.toUniqueEntity).jsonResult)

  def createFor(year: Int) =
    contextFrom(Create).asyncAction { _ =>
      (for {
        blacklists     <- blacklistService.fetchLegalHolidays(year)
        partialCreated <- blacklistDao.createManyPartial(blacklists)
        (succeeded, failed) = unwrapTrys(partialCreated)
      } yield (blacklists.map(_.toUniqueEntity), succeeded.map(_.toUniqueEntity), failed)).jsonResult
    }

  def preview(year: Int) =
    contextFrom(Create).asyncAction(_ =>
      blacklistService.fetchLegalHolidays(year).map(_.map(_.toUniqueEntity)).jsonResult
    )

  def createFromRange() =
    contextFrom(Create).asyncAction { request =>
      parseJson[BlacklistRangeCreationRequest](request)
        .flatMap(r => blacklistDao.createMany(BlacklistService.fromRange(r.label, r.start, r.end)))
        .map(_.map(_.toUniqueEntity))
        .jsonResult
    }

  private def blacklist(request: Request[AnyContent], id: UUID): Future[BlacklistDb] =
    parseJson[BlacklistProtocol](request)
      .map(p => BlacklistDb(p.label, p.date.sqlDate, p.start.sqlTime, p.end.sqlTime, p.global, id = id))

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get | GetAll => PartialSecureBlock(List(EmployeeRole))
    case _            => PartialSecureBlock(List(Admin))
  }
}
