package service

import java.time.LocalDate

import scala.concurrent.ExecutionContext.Implicits.global

import base.AsyncSpec
import base.TestBaseDefinition
import base.WSClientMock
import models.Blacklist
import org.mockito.Mockito.verify
import org.mockito.Mockito.when
import org.scalatest.wordspec.AnyWordSpec
import play.api.libs.json.Json
import utils.date.DateTimeOps._

final class BlacklistApiServiceSpec extends AnyWordSpec with TestBaseDefinition with AsyncSpec with WSClientMock {
  private val service = new BlacklistApiService(wsClient)

  "A BlacklistApiService" should {
    "request NRW holidays for the specified year and block each entire day" in {
      when(wSResponse.status).thenReturn(200)
      when(wSResponse.json).thenReturn(
        Json.obj("Neujahr" -> Json.obj("datum" -> "2026-01-01"), "without date" -> Json.obj("hinweis" -> ""))
      )

      async(service.fetchLegalHolidays(2026)) { result =>
        verify(wsClient).url("https://feiertage-api.de/api/?jahr=2026&nur_land=NW")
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
      when(wSResponse.status).thenReturn(200)
      when(wSResponse.json).thenReturn(
        Json.obj("Neujahr" -> Json.obj("datum" -> "2026-01-01"), "Karfreitag" -> Json.obj("datum" -> "broken"))
      )
      async(service.fetchLegalHolidays(2026).failed)(_ => ())

      when(wSResponse.status).thenReturn(503)
      when(wSResponse.json).thenReturn(Json.obj("error" -> "down"))
      async(service.fetchLegalHolidays(2026).failed)(_.getMessage should include("503"))
    }
  }
}
