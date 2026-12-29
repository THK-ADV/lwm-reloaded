package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext

import logger.AccessLoggingAction.log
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

  def sync(id: UUID, preview: Boolean) =
    contextFrom(Update).asyncAction(log { _ =>
      val user = for {
        user <- userDao.getSingle(id, atomic = false) if user.isDefined
        res  <-
          if (preview) syncService.fetchUpdatedUser(user.get)
          else syncService.fetchAndUpdateUser(user.get)
      } yield res

      user.jsonResult { user =>
        Ok(
          Json.obj(
            "previous" -> user.previous,
            "updated"  -> user.updated
          )
        )
      }
    })

  /** Answers as soon as the sync has started, because it takes a while for all users. */
  def syncAll =
    contextFrom(Update).asyncAction(log { _ =>
      syncService.startSync().jsonResult { _ =>
        Ok("sync started")
      }
    })

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Update => PartialSecureBlock(List(Admin))
  }
}
