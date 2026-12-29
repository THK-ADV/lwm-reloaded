package service

import base.TestBaseDefinition
import dao.SemesterDao
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.mockito.MockitoSugar.mock

class SemesterServiceSpec extends AnyWordSpec with TestBaseDefinition {

  private val service = new SemesterService(mock[SemesterDao])

  "A SemesterServiceSpec" should {
    "create summer semester by year" in {
      val summer = service.summerSemester(2018)

      summer.label shouldBe "Sommersemester 2018"
      summer.abbreviation shouldBe "SoSe 18"
    }

    "create winter semester by year" in {
      val winter = service.winterSemester(2018)

      winter.label shouldBe "Wintersemester 2018/2019"
      winter.abbreviation shouldBe "WS 18/19"
    }
  }
}
