package utils

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure
import scala.util.Success
import scala.util.Try

import slick.dbio.DBIO

object Ops {

  implicit class OptionOps[A](val option: Option[A]) {
    def toTry(message: String): Try[A] =
      option match {
        case Some(a) => Success(a)
        case None    => Failure(new Throwable(message))
      }

    def toFuture: Future[A] = Future.fromTry(option.toTry("option was empty"))
  }

  def whenNonEmpty[A](f: Future[Seq[A]])(message: => String)(implicit ctx: ExecutionContext): Future[Seq[A]] =
    f.map(rows => if (rows.nonEmpty) rows else throw new Throwable(message))

  /** Aborts the surrounding transaction unless the predicate holds. */
  def ensure(predicate: Boolean, message: => String): DBIO[Unit] =
    if (predicate) DBIO.successful(()) else DBIO.failed(new Throwable(message))
}
