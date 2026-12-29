package controllers

import java.time.LocalDate
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import controllers.BlacklistController.BlacklistRangeCreationRequest
import dao.helper.TableFilter
import dao.BlacklistDao
import database.BlacklistDb
import database.BlacklistTable
import models.Blacklist
import models.BlacklistProtocol
import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole.Admin
import security.LWMRole.EmployeeRole
import security.SecurityActionChain
import service.BlacklistApiService
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateConverter
import utils.date.DateTimeOps.LocalTimeConverter
import utils.date.DateTimeOps.StringConverter

object BlacklistController {
  case class BlacklistRangeCreationRequest(label: String, start: LocalDate, end: LocalDate)

}

@Singleton
final class BlacklistController @Inject() (
    cc: ControllerComponents,
    val abstractDao: BlacklistDao,
    val blacklistService: BlacklistApiService,
    val securedAction: SecurityActionChain
) extends AbstractCRUDController[BlacklistProtocol, BlacklistTable, BlacklistDb, Blacklist](cc) {

  import scala.concurrent.ExecutionContext.Implicits.global

  protected implicit override val writes: Writes[Blacklist] = Blacklist.writes

  protected implicit override val reads: Reads[BlacklistProtocol] = BlacklistProtocol.reads

  def all(global: Option[Boolean], since: Option[String], until: Option[String]) =
    contextFrom(GetAll).asyncAction { _ =>
      def date(value: Option[String]) = value.map(_.localDate.get.sqlDate)

      abstractDao
        .get(
          List[Option[BlacklistTable => Rep[Boolean]]](
            global.map(BlacklistDao.globalFilter),
            date(since).map(TableFilter.sinceFilter),
            date(until).map(TableFilter.untilFilter)
          ).flatten
        )
        .jsonResult
    }

  def createFor(year: Int) =
    contextFrom(Create).asyncAction { implicit request =>
      import utils.Ops.unwrapTrys

      (for {
        blacklists     <- blacklistService.fetchLegalHolidays(year)
        partialCreated <- abstractDao.createManyPartial(blacklists)
        (succeeded, failed) = unwrapTrys(partialCreated)
      } yield (blacklists.map(_.toUniqueEntity), succeeded.map(_.toUniqueEntity), failed)).jsonResult
    }

  def preview(year: Int) =
    contextFrom(Create).asyncAction { _ =>
      blacklistService.fetchLegalHolidays(year).map(_.map(_.toUniqueEntity)).jsonResult
    }

  def createFromRange() =
    contextFrom(Create).asyncAction { request =>
      import service.BlacklistService.fromRange
      import utils.date.DateTimeJsonFormatter.readLocalDate
      implicit val blrReads: Reads[BlacklistRangeCreationRequest] = Json.reads[BlacklistRangeCreationRequest]

      (for {
        json <- parseJson(request)(using blrReads)
        blacklists = fromRange(json.label, json.start, json.end)
        created <- abstractDao.createMany(blacklists)
      } yield created.map(_.toUniqueEntity)).jsonResult
    }

  protected override def toDbModel(protocol: BlacklistProtocol, existingId: Option[UUID]): BlacklistDb = {
    BlacklistDb(
      protocol.label,
      protocol.date.sqlDate,
      protocol.start.sqlTime,
      protocol.end.sqlTime,
      protocol.global,
      id = existingId.getOrElse(UUID.randomUUID)
    )
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get | GetAll => PartialSecureBlock(List(EmployeeRole))
    case _            => PartialSecureBlock(List(Admin))
  }
}
