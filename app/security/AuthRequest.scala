package security

import models.Authority
import play.api.mvc.Request
import play.api.mvc.WrappedRequest

case class AuthRequest[A](private val unwrapped: Request[A], authorities: Seq[Authority])
    extends WrappedRequest[A](unwrapped)
