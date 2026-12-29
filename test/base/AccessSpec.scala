package base

import java.util.UUID

import scala.concurrent.Future

import auth.OAuthAuthorization
import dao.AbstractDaoSpec
import database.UserDb
import play.api.inject.bind
import play.api.inject.guice.GuiceableModule
import play.api.libs.json.JsValue
import play.api.mvc.Result
import play.api.test.FakeRequest
import play.api.test.Helpers._
import security.LWMRole

/** Sends requests through routing, authorization and the database to check who gets to see or change what. */
abstract class AccessSpec extends PostgresDbSpec {

  protected override def bindings: Seq[GuiceableModule] =
    Seq(bind(classOf[OAuthAuthorization]).to(classOf[HeaderAuthorization]))

  protected def role(role: LWMRole): UUID = AbstractDaoSpec.roles.find(_.label == role.label).get.id

  protected def send(user: UserDb, method: String, uri: String, body: Option[JsValue] = None): Future[Result] = {
    // Tokens always carry the CampusID in lower case, whatever is stored.
    val request = FakeRequest(method, uri).withHeaders(
      "X-User"   -> user.campusId.toLowerCase,
      "X-First"  -> user.firstname,
      "X-Status" -> user.status.label
    )
    body.fold(route(app, request).get)(json => route(app, request.withJsonBody(json)).get)
  }
}
