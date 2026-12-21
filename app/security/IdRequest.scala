package security

import play.api.mvc.Request
import play.api.mvc.WrappedRequest

case class IdRequest[A](unwrapped: Request[A], campusId: String) extends WrappedRequest[A](unwrapped)
