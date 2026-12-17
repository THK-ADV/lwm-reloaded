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
import database.helper.LdapUserStatus._
import database.UserDb
import keycloakapi.KeycloakApiService
import keycloakapi.KeycloakUser
import models.Employee
import models.Lecturer
import models.Student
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

  /** Every user takes two requests to Keycloak, which should not be flooded. */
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
    degreeIds().flatMap(fetchUpdatedUser(user, _))

  def fetchAndUpdateUser(user: User): Future[Updated] =
    degreeIds().flatMap(fetchAndUpdateUser(user, _))

  /** Continues with the other users if one fails. Logs no personal data, the cause is shown by syncing a single user. */
  def fetchAndUpdateUsers(users: Seq[User]): Future[Summary] = {
    val summary = for {
      degrees <- degreeIds()
      summary <- Source(users)
        .mapAsyncUnordered(Parallelism) { user =>
          fetchAndUpdateUser(user, degrees).transform { result =>
            if (result.isFailure) log.warn(s"user sync failed for user ${user.id}")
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

  private def degreeIds(): Future[Map[String, UUID]] =
    degreeDao.get(atomic = false).map(_.map(d => d.abbreviation.toLowerCase -> d.id).toMap)

  private def fetchUpdatedUser(user: User, degrees: Map[String, UUID]): Future[Updated] =
    for {
      (existing, res) <- apiService.fetchUser(user)(_.systemId)
      updated         <- update(existing, res)(e => degrees.get(e.toLowerCase))
        .fold(err => Future.failed(new Throwable(err)), Future.successful)
    } yield Updated(user, updated)

  private def fetchAndUpdateUser(user: User, degrees: Map[String, UUID]): Future[Updated] =
    for {
      fetched <- fetchUpdatedUser(user, degrees)
      stored  <- userDao.update(toUserDb(fetched.updated))
    } yield fetched.copy(updated = stored.toUniqueEntity)

  def update(
      existing: User,
      res: JsResult[KeycloakUser]
  )(enrollmentId: String => Option[UUID]): Either[String, User] = {
    def findDegree(e: String): Either[String, UUID] =
      enrollmentId(e).toRight(s"no degree found for $e")

    res match {
      case JsSuccess(latest, _) if existing.systemId.toLowerCase == latest.systemId.toLowerCase =>
        existing match {
          case employee: Employee =>
            Right(updateEmployee(latest, employee))
          case lecturer: Lecturer =>
            Right(updateLecturer(latest, lecturer))
          case student: Student =>
            latest.registrationId
              .zip(latest.degreeAbbrev)
              .toRight(
                "student must have a registration id and an enrollment"
              )
              .flatMap(a => findDegree(a._2).map(id => (a._1, id)))
              .map {
                case (reg, deg) =>
                  updateStudent(latest, student, reg, deg)
              }
        }
      case JsSuccess(_, _) =>
        Left("user miss match: keycloak returned a user with another system id")
      case JsError(errors) =>
        val errs = errors.map(a => a._2.mkString(",")).mkString(",")
        Left(s"failed to update the user, because: $errs")
    }
  }

  private def updateStudent(
      latest: KeycloakUser,
      student: Student,
      registrationId: String,
      degree: UUID
  ) = {
    student.copy(
      systemId = latest.systemId,
      campusId = latest.campusId,
      lastname = latest.lastname,
      firstname = latest.firstname,
      email = latest.email,
      registrationId = registrationId,
      enrollment = degree
    )
  }

  private def updateLecturer(latest: KeycloakUser, lecturer: Lecturer) =
    lecturer.copy(
      systemId = latest.systemId,
      campusId = latest.campusId,
      lastname = latest.lastname,
      firstname = latest.firstname,
      email = latest.email
    )

  private def updateEmployee(latest: KeycloakUser, employee: Employee) =
    employee.copy(
      systemId = latest.systemId,
      campusId = latest.campusId,
      lastname = latest.lastname,
      firstname = latest.firstname,
      email = latest.email
    )

  private def toUserDb(user: User): UserDb =
    user match {
      case Employee(systemId, campusId, lastname, firstname, email, id) =>
        UserDb(
          systemId,
          campusId,
          lastname,
          firstname,
          email,
          EmployeeStatus,
          None,
          None,
          id = id
        )
      case Lecturer(systemId, campusId, lastname, firstname, email, id) =>
        UserDb(
          systemId,
          campusId,
          lastname,
          firstname,
          email,
          LecturerStatus,
          None,
          None,
          id = id
        )
      case Student(
            systemId,
            campusId,
            lastname,
            firstname,
            email,
            registrationId,
            enrollment,
            id
          ) =>
        UserDb(
          systemId,
          campusId,
          lastname,
          firstname,
          email,
          StudentStatus,
          Some(registrationId),
          Some(enrollment),
          id = id
        )
    }
}
