package service

import java.time.LocalDate
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import database.BlacklistDb
import play.api.libs.json.JsObject
import play.api.libs.ws.WSClient

class BlacklistApiService @Inject() (ws: WSClient) {

  def fetchLegalHolidays(year: Int)(implicit executor: ExecutionContext): Future[List[BlacklistDb]] =
    ws.url(s"https://feiertage-api.de/api/?jahr=$year&nur_land=NW").get().map { response =>
      if (response.status != 200) throw new IllegalStateException(s"holiday download failed (${response.status})")
      // Entries without a date are remarks. A malformed date fails, otherwise a holiday would be missing unnoticed.
      for {
        (name, holiday) <- response.json.as[JsObject].fields.toList
        date            <- (holiday \ "datum").validateOpt[LocalDate].get
      } yield BlacklistDb.entireDay(s"NRW $year - $name", date, global = true)
    }
}
