package utils

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure
import scala.util.Success
import scala.util.Try

import play.api.libs.json.JsPath
import play.api.libs.json.OWrites
import play.api.libs.json.Writes
import slick.dbio.DBIO

object Ops {

  implicit class JsPathX(p: JsPath) {
    def writeSet[A](implicit w: Writes[A]): OWrites[Set[A]] =
      Writes.at[Set[A]](p)(using Writes.set(using w))

    def writeSeq[A](implicit w: Writes[A]): OWrites[Seq[A]] =
      Writes.at[Seq[A]](p)(using Writes.seq(using w))
  }

  implicit class FutureOps[T](val futures: List[Future[T]])(implicit executionContext: ExecutionContext) {

    def asTrys: Future[List[Try[T]]] =
      Future.sequence(futures.map(_.transform(Success(_))))
  }

  implicit class OptionOps[A](val option: Option[A]) {
    def toTry(message: String): Try[A] =
      option match {
        case Some(a) => Success(a)
        case None    => Failure(new Throwable(message))
      }

    def toFuture: Future[A] = Future.fromTry(option.toTry("option was empty"))
  }

  def unwrapTrys[T](
      partialCreated: List[Try[T]]
  ): (List[T], List[Throwable]) = {
    val succeeded = partialCreated.collect { case Success(s) => s }
    val failed    = partialCreated.collect { case Failure(e) => e }

    (succeeded, failed)
  }

  // This is a copy of scalas withFilter function, where you can provide a custom message for the failure case
  def when[A](f: Future[A])(p: A => Boolean)(elseMsg: () => String)(implicit ctx: ExecutionContext): Future[A] =
    f.map(r => if (p(r)) r else throw new Throwable(elseMsg()))

  def whenNonEmpty[A](f: Future[Seq[A]])(elseMsg: () => String)(implicit ctx: ExecutionContext): Future[Seq[A]] =
    when(f)(_.nonEmpty)(elseMsg)

  def whenDefined[A](f: Future[Option[A]], elseMsg: () => String)(implicit ctx: ExecutionContext): Future[Option[A]] =
    when(f)(_.isDefined)(elseMsg)

  def unwrap[A](f: Future[Option[A]], elseMsg: () => String)(implicit ctx: ExecutionContext): Future[A] =
    whenDefined(f, elseMsg).map(_.get)

  /** Aborts the surrounding transaction unless the predicate holds. */
  def ensure(predicate: Boolean, message: => String): DBIO[Unit] =
    if (predicate) DBIO.successful(()) else DBIO.failed(new Throwable(message))
}
