package base

import scala.concurrent.Future

import auth.OAuthAuthorization
import auth.UserToken
import auth.VerifiedToken
import play.api.mvc.Request

/** Takes the system id of the current user from the header `X-User`, which stands for the token. */
class HeaderAuthorization extends OAuthAuthorization {
  def authorized[R](request: Request[R]): Future[VerifiedToken] =
    request.headers.get("X-User") match {
      case Some(id) => Future.successful(UserToken("", "", "", id, id, "", "", None, None))
      case None     => Future.failed(new Throwable("no token"))
    }
}
