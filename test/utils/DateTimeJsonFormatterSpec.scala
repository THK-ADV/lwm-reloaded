package utils

import java.time.LocalDate
import java.time.LocalDateTime
import java.time.LocalTime

import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec
import play.api.libs.json.JsObject
import play.api.libs.json.JsString

class DateTimeJsonFormatterSpec extends AnyWordSpec with TestBaseDefinition {

  import utils.date.DateTimeJsonFormatter.readLocalDate
  import utils.date.DateTimeJsonFormatter.readLocalTime
  import utils.date.DateTimeJsonFormatter.writeLocalDate
  import utils.date.DateTimeJsonFormatter.writeLocalDateTime
  import utils.date.DateTimeJsonFormatter.writeLocalTime

  "A DateTimeJsonFormatterSpec" should {

    "parse json to LocalDate and LocalTime" in {
      val localDateJson = JsString("2019-01-01")
      val localTimeJson = JsString("17:13:50")

      readLocalDate.reads(localDateJson).asEither.value shouldEqual LocalDate.of(2019, 1, 1)
      readLocalTime.reads(localTimeJson).asEither.value shouldEqual LocalTime.of(17, 13, 50)
    }

    "write LocalDate, LocalTime and LocalDateTime to json" in {
      val date = LocalDate.of(1990, 2, 5)
      val time = LocalTime.of(15, 33, 10)
      val dt   = LocalDateTime.of(2018, 3, 16, 18, 33, 15)

      writeLocalDate.writes(date) shouldEqual JsString("1990-02-05")
      writeLocalTime.writes(time) shouldEqual JsString("15:33:10")
      writeLocalDateTime.writes(dt) shouldEqual JsString("2018-03-16T18:33")
    }

    "fail parsing LocalDate and LocalTime" in {
      readLocalDate.reads(JsString("dadsads")).isError shouldBe true
      readLocalDate.reads(JsString("2026-02-30")).isError shouldBe true
      readLocalTime.reads(JsString("dadsads")).isError shouldBe true
      readLocalDate.reads(JsObject.empty).isError shouldBe true
      readLocalTime.reads(JsObject.empty).isError shouldBe true
    }
  }
}
