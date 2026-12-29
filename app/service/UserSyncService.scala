package service

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.DegreeDao
import dao.UserDao
import database.UserDb
import keycloakapi.KeycloakApiService
import keycloakapi.KeycloakUser
import models.User

object UserSyncService {

  case class Updated(previous: User, updated: User)
}

@Singleton
class UserSyncService @Inject() (
    private val apiService: KeycloakApiService,
    private val userDao: UserDao,
    private val degreeDao: DegreeDao,
    private implicit val ctx: ExecutionContext
) {

  import UserSyncService._

  def fetchAndUpdateUser(user: User): Future[Updated] =
    if (!UserDb.hasCampusId(user.campusId)) Future.failed(new IllegalArgumentException("Missing CampusID"))
    else
      for {
        degrees <- degreeDao.campusDegrees()
        latest  <- apiService.fetchUser(user.campusId)
        profile = update(user.id, user.campusId, latest)(degrees)
        stored <- userDao.createOrUpdateWithBasicAuthority(profile, Some(user.id))
      } yield Updated(user, stored.toUniqueEntity)

  private[service] def update(id: UUID, campusId: String, latest: KeycloakUser)(degrees: Map[String, UUID]): UserDb =
    if (campusId.equalsIgnoreCase(latest.campusId)) latest.toUserDb(degrees).copy(id = id, campusId = campusId)
    else throw new IllegalArgumentException("CampusID mismatch")
}
