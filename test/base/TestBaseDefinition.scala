package base

import org.scalatest._
import org.scalatest.matchers.should.Matchers
import org.scalatest.concurrent.ScalaFutures

trait TestBaseDefinition
    extends BeforeAndAfterAll
    with BeforeAndAfterEach
    with Matchers
    with ScalaFutures
    with OptionValues
    with EitherValues
    with TryValues {
  this: Suite =>

  // not implicit, otherwise ScalaTest's `===` shadows Slick's column comparison
  override def convertToEqualizer[T](left: T): Equalizer[T] = super.convertToEqualizer(left)
}
