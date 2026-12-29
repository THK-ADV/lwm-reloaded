package base

import scala.concurrent.Future

import org.scalatest.time.Seconds
import org.scalatest.time.Span

trait AsyncSpec {
  self: TestBaseDefinition =>
  final def async[R](future: Future[R]): (R => Unit) => Unit = whenReady(future, timeout(Span(90, Seconds)))

  final def failing(message: String)(future: Future[Any]): Unit =
    async(future.failed)(_.getMessage should include(message))
}
