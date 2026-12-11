package service

import java.time.LocalDate
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import database.BlacklistDb
import play.api.libs.json.JsObject
import play.api.libs.json.JsValue
import utils.date.DateTimeFormatterPattern

trait BlacklistApiService {
  def fetchLegalHolidays(year: Int)(implicit executor: ExecutionContext): Future[List[BlacklistDb]]

  protected def shortLegalHolidayLabel(year: Int) = s"NRW $year"

  protected def legalHolidayLabel(year: Int, holiday: String) = s"${shortLegalHolidayLabel(year)} - $holiday"

  protected def uri(year: Int) = s"http://feiertage.jarmedia.de/api/?jahr=$year&nur_land=NW"
}

final class BlacklistApiServiceImpl @Inject() (ws: Webservice)
    extends BlacklistApiService
    with DateTimeFormatterPattern {

  def fetchLegalHolidays(year: Int)(implicit executor: ExecutionContext): Future[List[BlacklistDb]] = {
    ws.get(uri(year))(j => parse(j, year))
  }

  def parse(json: JsValue, year: Int): List[BlacklistDb] = {
    val blacklists = for {
      (key, value) <- json.asOpt[JsObject].toList.flatMap(_.fields) if (value \ "datum").isDefined
      dateString = (value \ "datum").as[String]
      date       = LocalDate.parse(dateString, dateFormatter)
    } yield BlacklistDb.entireDay(legalHolidayLabel(year, key), date, global = true)

    blacklists.toList
  }
}
