package controllers.helper

import java.util.UUID

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.ModelAlreadyExists
import dao.helper.MultipleEntitiesFound
import models.RawJson
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import play.api.libs.json.Writes
import play.api.mvc.BaseController
import play.api.mvc.Result

object ResultOps {
  // Conflicts and database errors can contain the stored row, including personal data.
  def clientMessage(throwable: Throwable): String =
    throwable match {
      case _: ModelAlreadyExists[?]    => "model already exists"
      case _: MultipleEntitiesFound[?] => "multiple entities found"
      case _: java.sql.SQLException    => "database operation failed"
      case _                           => throwable.getMessage
    }
}

trait ResultOps {
  self: BaseController =>

  protected def errorJson(throwable: Throwable): JsValue = msgJson(ResultOps.clientMessage(throwable))

  private def msgJson(msg: String): JsValue = Json.obj("message" -> msg)

  protected def badRequest(throwable: Throwable): Result = BadRequest(errorJson(throwable))

  protected def ok[A](entity: A)(implicit writes: Writes[A]): Result = Ok(Json.toJson(entity))

  protected def notFound(element: String): Result = NotFound(msgJson(s"No such element for $element"))

  /**
   * Course roles are checked against the path only. Answers 404 if nothing matches, e.g. because the addressed element
   * is part of another course.
   */
  protected final def ifFound(matches: Future[Int], id: UUID)(
      result: => Future[Result]
  )(implicit executor: ExecutionContext): Future[Result] =
    matches.flatMap(n => if (n > 0) result else Future.successful(notFound(id.toString)))

  implicit class OptionResult[A](val future: Future[Option[A]]) {
    def jsonResult(idForMessage: String)(implicit writes: Writes[A], executor: ExecutionContext): Future[Result] =
      future.map(_.fold(notFound(idForMessage))(ok(_)))
  }

  implicit class CreatedResult[A](val future: Future[A]) {
    def created(implicit writes: Writes[A], executor: ExecutionContext): Future[Result] =
      future.map(a => Created(Json.toJson(a)))

    def jsonResult(implicit writes: Writes[A], executor: ExecutionContext): Future[Result] =
      future.map(ok(_))
  }

  implicit class RawResult(val future: Future[RawJson]) {
    def rawResult(implicit executor: ExecutionContext): Future[Result] =
      future.map(Ok(_))

    def rawCreated(implicit executor: ExecutionContext): Future[Result] =
      future.map(Created(_))
  }

  implicit class OptionalRawResult(val future: Future[Option[RawJson]]) {
    def rawResult(idForMessage: String)(implicit executor: ExecutionContext): Future[Result] =
      future.map(_.fold(notFound(idForMessage))(Ok(_)))
  }

  implicit class PartialResult[A](val future: Future[(Seq[A], Seq[A], List[Throwable])]) {
    def jsonResult(implicit writes: Writes[A], executor: ExecutionContext): Future[Result] =
      future
        .map { res =>
          val (attempted, created, throwable) = res
          val status                          = if (created.isEmpty) "KO" else if (throwable.isEmpty) "OK" else "Partial OK"

          ok(
            Json.obj(
              "status"    -> status,
              "attempted" -> Json.toJson(attempted),
              "created"   -> Json.toJson(created),
              "failed"    -> Json.toJson(throwable.map(ResultOps.clientMessage))
            )
          )
        }
  }

}
