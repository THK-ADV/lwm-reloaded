package security

import play.api.mvc.Request
import play.api.mvc.WrappedRequest

case class IdRequest[A](unwrapped: Request[A], systemId: String) extends WrappedRequest[A](unwrapped)
