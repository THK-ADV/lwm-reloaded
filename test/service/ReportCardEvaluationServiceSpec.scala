package service

import java.util.UUID

import base.TestBaseDefinition
import models.ReportCardEntryType
import org.scalatest.wordspec.AnyWordSpec

class ReportCardEvaluationServiceSpec extends AnyWordSpec with TestBaseDefinition {

  import service.ReportCardEvaluationService._

  "A ReportCardEvaluationServiceSpec" should {
    "fast forward an evaluation by setting all bools to true" in {
      val student = UUID.randomUUID
      val labwork = UUID.randomUUID

      val evals = fastForwardStudent(student, labwork)

      evals.map(_.label).toSet shouldBe ReportCardEntryType.all.map(_.entryType)
      evals.foreach { eval =>
        eval.student shouldBe student
        eval.labwork shouldBe labwork
        eval.int shouldBe FastForwardValue
        eval.bool shouldBe true
      }
    }
  }

  "fast rewind an evaluation by setting all bools to false" in {
    val student = UUID.randomUUID
    val labwork = UUID.randomUUID

    val evals = fireStudent(student, labwork)

    evals.map(_.label).toSet shouldBe ReportCardEntryType.all.map(_.entryType)
    evals.foreach { eval =>
      eval.student shouldBe student
      eval.labwork shouldBe labwork
      eval.int shouldBe FireValue
      eval.bool shouldBe false
    }
  }
}
