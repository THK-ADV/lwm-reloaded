package service

import base.TestBaseDefinition
import dao.SemesterDao
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.mockito.MockitoSugar.mock

class SemesterServiceSpec extends AnyWordSpec with TestBaseDefinition {

  "A SemesterServiceSpec" should {
    "create both semesters of a year" in {
      val service = new SemesterService(mock[SemesterDao])

      List(service.summerSemester(2018), service.winterSemester(2018)).map(s =>
        (s.label, s.abbreviation, s"${s.start} ${s.end} ${s.examStart}")
      ) shouldBe List(
        ("Sommersemester 2018", "SoSe 18", "2018-03-01 2018-08-31 2018-08-17"),
        ("Wintersemester 2018/2019", "WS 18/19", "2018-09-01 2019-02-28 2019-02-14")
      )
    }
  }
}
