package controllers.helper

import auth.UserToken
import play.api.libs.typedmap.TypedKey
import play.api.mvc.Request
import security.CurrentUser

trait RequestOps {

  implicit class RebaseRequest[A](val request: Request[A]) {
    def appending(query: (String, Seq[String])*): Request[A] = {
      val queryString = query.foldLeft(request.queryString)(_ + _)
      overrideQueryString(queryString)
    }

    def overrideQueryString(query: Map[String, Seq[String]]): Request[A] = {
      val headers = request.withTarget(request.target.withQueryString(query))
      Request(headers, request.body)
    }

    def withUserToken(userToken: UserToken): Request[A] =
      request.addAttr(RequestOps.UserToken, userToken)

    def userToken: Option[UserToken] = request.attrs.get(RequestOps.UserToken)

    def systemId: Option[String] = userToken.map(_.systemId)

    def withCurrentUser(user: CurrentUser): Request[A] = request.addAttr(RequestOps.CurrentUser, user)

    /** Defined for every request which passed a secured action. */
    def currentUser: Option[CurrentUser] = request.attrs.get(RequestOps.CurrentUser)
  }

}

object RequestOps {
  val UserToken   = TypedKey.apply[UserToken]("userToken")
  val CurrentUser = TypedKey.apply[CurrentUser]("currentUser")
}
