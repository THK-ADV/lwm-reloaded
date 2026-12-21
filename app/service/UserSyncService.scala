package service

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure
import scala.util.Success

import dao.DegreeDao
import dao.UserDao
import database.UserDb
import keycloakapi.KeycloakApiService
import keycloakapi.KeycloakUser
import models.User
import org.apache.pekko.stream.scaladsl.Source
import org.apache.pekko.stream.Materializer
import play.api.libs.json.JsError
import play.api.libs.json.JsResult
import play.api.libs.json.JsSuccess
import play.api.Logger

object UserSyncService {

  case class Updated(previous: User, updated: User)

  case class Summary(updated: Int, failed: Int)

  /** Bound both profile lookups and concurrent database writes. */
  private val Parallelism = 4

  private val log = Logger("userSync")
}

@Singleton
class UserSyncService @Inject() (
    private val apiService: KeycloakApiService,
    private val userDao: UserDao,
    private val degreeDao: DegreeDao,
    private implicit val ctx: ExecutionContext,
    private implicit val materializer: Materializer
) {

  import UserSyncService._

  def fetchUpdatedUser(user: User): Future[Updated] =
    degreeDao
      .campusDegrees()
      .flatMap(fetchProfile(user.id, user.campusId, _))
      .map(profile => Updated(user, profile.toUniqueEntity))

  def fetchAndUpdateUser(user: User): Future[Updated] =
    degreeDao
      .campusDegrees()
      .flatMap(store(user.id, user.campusId, _))
      .map(stored => Updated(user, stored.toUniqueEntity))

  /** Fail before accepting the background job if the service account cannot authenticate. */
  def startSync(): Future[Unit] =
    for {
      _        <- apiService.authenticate
      accounts <- userDao.syncAccounts()
    } yield {
      fetchAndUpdateUsers(accounts)
      ()
    }

  /** Continues with the other users if one fails. Logs no personal data, the cause is shown by syncing a single user. */
  private[service] def fetchAndUpdateUsers(users: Seq[(UUID, String)]): Future[Summary] = {
    val summary = for {
      degrees <- degreeDao.campusDegrees()
      summary <- Source(users)
        .mapAsyncUnordered(Parallelism) {
          case (id, campusId) =>
            store(id, campusId, degrees).transform { result =>
              if (result.isFailure) log.warn(s"user sync failed for user $id")
              Success(result.isSuccess)
            }
        }
        .runFold(Summary(0, 0)) { (summary, updated) =>
          if (updated) summary.copy(updated = summary.updated + 1) else summary.copy(failed = summary.failed + 1)
        }
    } yield summary

    summary.onComplete {
      case Success(s) => log.info(s"user sync finished, ${s.updated} updated and ${s.failed} failed")
      case Failure(e) => log.error("user sync aborted", e)
    }
    summary
  }

  private def store(id: UUID, campusId: String, degrees: Map[String, UUID]): Future[UserDb] =
    fetchProfile(id, campusId, degrees).flatMap(userDao.createOrUpdateWithBasicAuthority(_, Some(id)))

  private def fetchProfile(id: UUID, campusId: String, degrees: Map[String, UUID]): Future[UserDb] =
    if (!UserDb.hasCampusId(campusId)) Future.failed(new IllegalArgumentException("Missing CampusID"))
    else apiService.fetchUser(campusId).map(result => update(id, campusId, result)(degrees))

  private[service] def update(id: UUID, campusId: String, res: JsResult[KeycloakUser])(
      degrees: Map[String, UUID]
  ): UserDb =
    res match {
      case JsSuccess(latest, _) if campusId.equalsIgnoreCase(latest.campusId) =>
        latest.toUserDb(degrees).copy(id = id, campusId = campusId)
      case JsSuccess(_, _) => throw new IllegalArgumentException("CampusID mismatch")
      case JsError(_)      => throw new IllegalArgumentException("Missing or invalid CampusID profile")
    }
}
