package base

import scala.concurrent.Future

import auth.OAuthAuthorization
import auth.UserToken
import database.helper.UserStatus
import keycloakapi.KeycloakUser
import play.api.mvc.Request

/** Takes the CampusID of the current user from the header `X-User`, which stands for the token. */
class HeaderAuthorization extends OAuthAuthorization {
  def authorized[R](request: Request[R]): Future[UserToken] =
    request.headers.get("X-User") match {
      case Some(id) =>
        val status = UserStatus(request.headers.get("X-Status").getOrElse("employee")).get
        Future.successful(
          UserToken(
            "test",
            KeycloakUser(request.headers.get("X-First").getOrElse(""), "Last", "mail", id, status, Nil, Some("001"))
          )
        )
      case None => Future.failed(new Throwable("no token"))
    }
}
