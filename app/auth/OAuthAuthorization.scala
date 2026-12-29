package auth

import scala.concurrent.Future

import play.api.mvc.Request

trait OAuthAuthorization {
  import auth.OAuthAuthorization._

  def authorized[R](request: Request[R]): Future[UserToken]

  def bearerToken(request: Request[?]): Option[String] =
    request.headers.get(AuthorizationHeader).map(_.split(" ")).collect {
      case Array(scheme, token) if scheme.equalsIgnoreCase(BearerPrefix) => token
    }
}

object OAuthAuthorization {
  val AuthorizationHeader = "Authorization"
  val BearerPrefix        = "Bearer"
}
