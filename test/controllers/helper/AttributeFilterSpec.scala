package controllers.helper

import java.time.LocalDateTime

import base.TestBaseDefinition
import org.scalatest.wordspec.AnyWordSpec
import utils.date.DateTimeOps.LocalDateTimeConverter

final class AttributeFilterSpec extends AnyWordSpec with TestBaseDefinition with AttributeFilter {

  private val attributes = Map(
    "firstAttribute"  -> Seq("firstValue"),
    "secondAttribute" -> Seq("secondValue"),
    "thirdAttribute"  -> Seq("thirdValue")
  )

  "A AttributeFilterSpec " should {

    "extract default attributes when each is given" in {
      val queryString = Map(
        atomicAttribute       -> Seq(false.toString),
        validAttribute        -> Seq(true.toString),
        lastModifiedAttribute -> Seq(LocalDateTime.now.timestamp.getTime.toString)
      )

      val (attr, defaults)  = extractAttributes(queryString ++ attributes)
      val defaultAttributes = DefaultAttributes(
        queryString(atomicAttribute).head.toBoolean,
        queryString(validAttribute).head.toBoolean,
        queryString(lastModifiedAttribute).headOption
      )

      defaults shouldBe defaultAttributes
      attr shouldBe attributes
    }

    "extract default attributes when some are given" in {
      val qs1 = Map(atomicAttribute -> Seq(false.toString))
      val qs2 = Map(validAttribute -> Seq(false.toString))
      val qs3 = Map(
        atomicAttribute       -> Seq(false.toString),
        lastModifiedAttribute -> Seq(LocalDateTime.now.timestamp.getTime.toString)
      )

      val (attr1, defaults1) = extractAttributes(qs1 ++ attributes)
      val (attr2, defaults2) = extractAttributes(qs2 ++ attributes)
      val (attr3, defaults3) = extractAttributes(qs3 ++ attributes)

      val defaultAttributes1 = DefaultAttributes(qs1(atomicAttribute).head.toBoolean)
      val defaultAttributes2 = DefaultAttributes(valid = qs2(validAttribute).head.toBoolean)
      val defaultAttributes3 = DefaultAttributes(
        atomic = qs3(atomicAttribute).head.toBoolean,
        lastModified = qs3(lastModifiedAttribute).headOption
      )

      defaults1 shouldBe defaultAttributes1
      defaults2 shouldBe defaultAttributes2
      defaults3 shouldBe defaultAttributes3
      attr1 shouldBe attributes
      attr2 shouldBe attributes
      attr3 shouldBe attributes
    }

    "distinguish absent attributes from malformed or empty values" in {
      val invalid = Map(atomicAttribute -> Seq("x"), validAttribute -> Seq.empty, lastModifiedAttribute -> Seq("x"))
      extractAttributes(invalid) shouldBe (Map.empty, DefaultAttributes(atomic = false))
      extractAttributes(Map(atomicAttribute -> Seq.empty))._2.atomic shouldBe false
      extractAttributes(Map.empty, defaultAtomic = false)._2.atomic shouldBe false
      extractAttributes(Map(lastModifiedAttribute -> Seq("+001", "2")))._2.lastModified shouldBe Some("1")
    }

    "extract default attributes by default" in {
      val (attr, defaults)  = extractAttributes(attributes)
      val defaultAttributes = DefaultAttributes()

      defaults shouldBe defaultAttributes
      attr shouldBe attributes
    }
  }
}
