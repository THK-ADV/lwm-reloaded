package security

import java.util.UUID

import security.LWMRole.Admin
import security.LWMRole.God

/** A role the user holds, limited to `course` if there is one. */
case class Grant(role: String, course: Option[UUID])

/** The user who sent a request with the roles valid at that time. Loaded once per request. */
case class CurrentUser(id: UUID, grants: Seq[Grant]) {

  def courses: Seq[UUID] = grants.flatMap(_.course).distinct

  /** Admins may do everything, except what is reserved for `God`, which nobody is. */
  def isAuthorized(course: Option[UUID], required: List[LWMRole]): Boolean =
    !required.contains(God) && grants.exists { grant =>
      grant.role == Admin.label || (grant.course == course && required.exists(_.label == grant.role))
    }
}
