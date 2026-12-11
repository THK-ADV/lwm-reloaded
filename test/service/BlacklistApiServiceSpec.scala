package service

import java.time.LocalDateTime

import base.TestBaseDefinition
import models.Blacklist
import org.scalatest.time.Seconds
import org.scalatest.time.Span
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite

final class BlacklistApiServiceSpec extends AnyWordSpec with TestBaseDefinition with GuiceOneAppPerSuite {

  import scala.concurrent.ExecutionContext.Implicits.global

  val blacklistService = app.injector.instanceOf(classOf[BlacklistApiService])

  "A BlacklistApiServiceSpec" should {

    "fetch blacklists from an external api" in {
      import utils.date.DateTimeOps.{ SqlDateConverter, SqlTimeConverter }
      val year = LocalDateTime.now.getYear

      val future = blacklistService.fetchLegalHolidays(year)
      whenReady(future, timeout(Span(5, Seconds))) { result =>
        result should not be empty

        result.foreach { bl =>
          bl.date.localDate.getYear shouldBe year.toInt
          bl.start.localTime shouldBe Blacklist.startOfDay
          bl.end.localTime shouldBe Blacklist.endOfDay
          bl.global shouldBe true
        }
      }
    }
  }
}
