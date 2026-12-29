package keycloakapi

import java.util.UUID

import base.TestBaseDefinition
import database.helper.UserStatus._
import org.scalatest.wordspec.AnyWordSpec

final class KeycloakUserSpec extends AnyWordSpec with TestBaseDefinition {

  private val degrees =
    List("ai", "mi", "itm", "wi", "em", "ti", "vb", "mim", "sonstiges").map(_ -> UUID.randomUUID).toMap
  private val student = KeycloakUser("First", "Last", "mail", "cid", StudentStatus, Nil, Some("001"))

  "A KeycloakUser" should {
    "enrol students by the first supported program with a degree, otherwise in Sonstiges" in {
      val expected = List(
        "ai"        -> List("IFB", "INF", "AI"),
        "mi"        -> List("MIB", "Mi", "unknown,MIB"),
        "itm"       -> List("ITM"),
        "wi"        -> List("WII", "WI"),
        "mim"       -> List("MIM"),
        "sonstiges" -> List("", "unknown", "DSS", "ING", "EM", "TI", "VB", "WIV")
      )
      for {
        (degree, programs) <- expected
        codes              <- programs
      }
        withClue(codes) {
          val user = student.copy(studyPrograms = codes.split(',').toList).toUserDb(degrees)
          user.registrationId shouldBe Some("001")
          user.enrollment shouldBe Some(degrees(degree))
        }
    }

    "require a student number of students and omit student data of employees and lecturers" in {
      an[IllegalArgumentException] should be thrownBy student.copy(registrationId = None).toUserDb(degrees)
      for (status <- List(EmployeeStatus, LecturerStatus)) {
        val user = student.copy(status = status, studyPrograms = List("MIB")).toUserDb(degrees)
        (user.status, user.registrationId, user.enrollment) shouldBe (status, None, None)
      }
    }
  }
}
