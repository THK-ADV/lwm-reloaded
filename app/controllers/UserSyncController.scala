package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import dao.UserDao
import play.api.libs.json.Json
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import security.LWMRole.Admin
import security.SecurityActionChain
import service.UserSyncService

@Singleton
class UserSyncController @Inject() (
    cc: ControllerComponents,
    val securedAction: SecurityActionChain,
    val syncService: UserSyncService,
    val userDao: UserDao,
    implicit val context: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps {

  /** `preview` used to show the change without writing it. Refuse it, a caller must not write by accident. */
  def sync(id: UUID, preview: Boolean) =
    contextFrom(Update).asyncAction { _ =>
      if (preview) Future.successful(BadRequest(Json.obj("message" -> "preview is not supported")))
      else
        for {
          user <- userDao.getSingle(id, atomic = false) if user.isDefined
          sync <- syncService.fetchAndUpdateUser(user.get)
        } yield Ok(Json.obj("previous" -> sync.previous, "updated" -> sync.updated))
    }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Update => PartialSecureBlock(List(Admin))
  }
}
