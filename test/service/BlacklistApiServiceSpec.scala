package service

import java.time.LocalDate

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

import base.TestBaseDefinition
import database.BlacklistDb
import models.Blacklist
import org.mockito.Mockito.when
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.mockito.MockitoSugar.mock
import play.api.libs.json.JsObject
import play.api.libs.json.Json
import play.api.libs.ws.WSClient
import play.api.libs.ws.WSRequest
import play.api.libs.ws.WSResponse
import utils.date.DateTimeOps._

final class BlacklistApiServiceSpec extends AnyWordSpec with TestBaseDefinition {

  private def fetch(json: JsObject, status: Int = 200): Future[List[BlacklistDb]] = {
    val client   = mock[WSClient]
    val request  = mock[WSRequest]
    val response = mock[WSResponse]
    when(client.url("https://feiertage-api.de/api/?jahr=2026&nur_land=NW")).thenReturn(request)
    when(request.get()).thenReturn(Future.successful(response))
    when(response.status).thenReturn(status)
    when(response.json).thenReturn(json)
    new BlacklistApiService(client).fetchLegalHolidays(2026)
  }

  private val newYear = "Neujahr" -> Json.toJsFieldJsValueWrapper(Json.obj("datum" -> "2026-01-01"))

  "A BlacklistApiService" should {
    "request NRW holidays for the specified year and block each entire day" in {
      async(fetch(Json.obj(newYear, "without date" -> Json.obj("hinweis" -> "")))) { result =>
        result should have size 1
        val holiday = result.head
        holiday.label shouldBe "NRW 2026 - Neujahr"
        holiday.date.localDate shouldBe LocalDate.of(2026, 1, 1)
        holiday.start.localTime shouldBe Blacklist.startOfDay
        holiday.end.localTime shouldBe Blacklist.endOfDay
        holiday.global shouldBe true
      }
    }

    "fail instead of leaving out a holiday" in {
      async(fetch(Json.obj(newYear, "Karfreitag" -> Json.obj("datum" -> "broken"))).failed)(_ => ())
      async(fetch(Json.obj("error" -> "down"), status = 503).failed)(_.getMessage should include("503"))
    }
  }
}
