package security

import play.api.mvc.Request
import play.api.mvc.WrappedRequest

case class AuthRequest[A](private val unwrapped: Request[A], user: CurrentUser) extends WrappedRequest[A](unwrapped)
