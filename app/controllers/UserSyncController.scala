package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext

import org.apache.pekko.actor.ActorSystem
import controllers.helper.AttributeFilter
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import controllers.helper.Secured
import dao.AuthorityDao
import dao.UserDao
import logger.AccessLoggingAction.log
import play.api.libs.json.Json
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import security.LWMRole.Admin
import security.LWMRole.God
import security.SecurityActionChain
import service.actor.UserSyncActor
import service.UserSyncService

@Singleton
class UserSyncController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val securedAction: SecurityActionChain,
    val syncService: UserSyncService,
    val userDao: UserDao,
    val system: ActorSystem,
    implicit val context: ExecutionContext
) extends AbstractController(cc)
    with Secured
    with SecureControllerContext
    with ResultOps
    with AttributeFilter {

  def sync(id: String) =
    contextFrom(Update).asyncAction(log { r =>
      val userId  = UUID.fromString(id)
      val preview = boolOf(r.queryString)("preview").getOrElse(false)
      val user    = for {
        user <- userDao.getSingle(userId, atomic = false) if user.isDefined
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

  def syncAll =
    contextFrom(Update).asyncAction(log { _ =>
      userDao
        .get(atomic = false)
        .map(xs => UserSyncActor.sync(system, syncService, xs))
        .jsonResult { _ =>
          Ok("sync started")
        }
    })

  protected override def contextFrom = {
    case Update => PartialSecureBlock(List(Admin))
    case _      => PartialSecureBlock(List(God))
  }

  protected override def restrictedContext(restrictionId: String) =
    forbiddenAction()
}
