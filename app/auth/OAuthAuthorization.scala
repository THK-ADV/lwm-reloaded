package auth

import scala.concurrent.Future

import play.api.mvc.Request

trait OAuthAuthorization {
  import auth.OAuthAuthorization._

  def authorized[R](request: Request[R]): Future[VerifiedToken]

  def bearerToken(request: Request[?]): Option[String] =
    request.headers
      .get(AuthorizationHeader)
      .map(_.split(" "))
      .filter(_.length == 2)
      .filter(_.head.equalsIgnoreCase(BearerPrefix))
      .map(_.last)
      .filter(_.nonEmpty)
}

object OAuthAuthorization {
  val AuthorizationHeader = "Authorization"
  val BearerPrefix        = "Bearer"
}
