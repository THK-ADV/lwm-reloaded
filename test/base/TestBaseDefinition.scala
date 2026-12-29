package base

import org.scalatest._
import org.scalatest.concurrent.ScalaFutures
import org.scalatest.matchers.should.Matchers

trait TestBaseDefinition
    extends BeforeAndAfterAll
    with BeforeAndAfterEach
    with Matchers
    with ScalaFutures
    with OptionValues
    with EitherValues
    with TryValues {
  this: Suite =>

  implicit override lazy val patienceConfig: PatienceConfig =
    PatienceConfig(org.scalatest.time.Span(60, org.scalatest.time.Seconds))

  // not implicit, otherwise ScalaTest's `===` shadows Slick's column comparison
  override def convertToEqualizer[T](left: T): Equalizer[T] = super.convertToEqualizer(left)
}
