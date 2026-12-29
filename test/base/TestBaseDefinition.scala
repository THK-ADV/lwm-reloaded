package base

import scala.concurrent.duration._
import scala.concurrent.Future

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

  final def async[R](future: Future[R])(assert: R => Assertion | Unit): Unit =
    whenReady(future, timeout(60.seconds))(assert): Unit

  final def failing(message: String)(future: Future[Any]): Unit =
    async(future.failed)(_.getMessage should include(message))

  // not implicit, otherwise ScalaTest's `===` shadows Slick's column comparison
  override def convertToEqualizer[T](left: T): Equalizer[T] = super.convertToEqualizer(left)
}
