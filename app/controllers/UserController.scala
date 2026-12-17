package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Try

import controllers.helper.RequestOps
import dao._
import database.helper.LdapUserStatus
import database.UserDb
import database.UserTable
import models._
import models.helper.Allowed
import models.helper.Almost
import models.helper.Denied
import models.helper.NotExisting
import models.UserProtocol.EmployeeProtocol
import models.UserProtocol.StudentProtocol
import play.api.libs.json._
import play.api.mvc.ControllerComponents
import play.api.mvc.Result
import security.LWMRole._
import security.SecurityActionChain

@Singleton
final class UserController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: UserDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractCRUDController[UserProtocol, UserTable, UserDb, User](cc) {

  import utils.Ops._

  protected implicit override val writes: Writes[User] = User.writes

  protected implicit override val reads: Reads[UserProtocol] =
    UserProtocol.reads

  protected override def toDbModel(
      protocol: UserProtocol,
      existingId: Option[UUID]
  ): UserDb = {
    val id = existingId.getOrElse(UUID.randomUUID)

    protocol match {
      case StudentProtocol(
            systemId,
            campusId,
            lastname,
            firstname,
            email,
            registrationId,
            enrollment
          ) =>
        UserDb(
          systemId,
          campusId,
          lastname,
          firstname,
          email,
          LdapUserStatus.StudentStatus,
          Some(registrationId),
          Some(enrollment),
          id = id
        )
      case EmployeeProtocol(systemId, campusId, lastname, firstname, email) =>
        UserDb(
          systemId,
          campusId,
          lastname,
          firstname,
          email,
          LdapUserStatus.EmployeeStatus,
          None,
          None,
          id = id
        )
    }
  }

  def createFromToken() =
    securedAction.authorizationAction.async { request =>
      val result = request.unwrapped.userToken match {
        case Some(token) =>
          for {
            result <- abstractDao.createOrUpdateWithBasicAuthority(
              token.systemId,
              token.campusId,
              token.lastName,
              token.firstName,
              token.email,
              token.status,
              token.registrationId,
              token.degreeAbbrev
            )
          } yield result.entity.toUniqueEntity
        case None =>
          Future.failed(
            new Throwable(s"no ${RequestOps.UserToken} found in request")
          )
      }

      result.created
    }

  /** Students only ask for themselves and see nothing of the partner but what `buddies` offers them. */
  def buddy(labwork: UUID, student: UUID, buddy: String) =
    PartialSecureBlock(List(StudentRole)).asyncAction { request =>
      request.currentUser.toFuture.flatMap { user =>
        if (user.id == student || user.isAuthorized(course = None, List(Admin))) buddyHint(labwork, student, buddy)
        else Future.successful(Forbidden(Json.obj("status" -> "KO", "message" -> "Insufficient permissions")))
      }
    }

  private def buddyHint(labwork: UUID, student: UUID, buddy: String): Future[Result] =
    abstractDao.buddyResult(student, buddy, labwork).jsonResult { result =>
      def hint(status: String, partner: Option[User], message: String, kind: String = result.toString) =
        ok(
          Json.obj(
            "status"  -> status,
            "type"    -> kind,
            "buddy"   -> partner.map(b => Json.obj("id" -> b.id, "systemId" -> b.systemId)),
            "message" -> s"Dein Partner $message"
          )
        )

      result match {
        case Allowed(b) =>
          hint("OK", Some(b), s"${b.systemId} hat Dich ebenfalls referenziert.")
        case Almost(b) =>
          hint(
            "OK",
            Some(b),
            s"${b.systemId} muss Dich ebenfalls referenzieren, ansonsten wird dieser Partnerwunsch nicht berücksichtigt."
          )
        case Denied(_) | NotExisting(_) =>
          hint(
            "KO",
            None,
            s"$buddy existiert nicht oder hat sich noch nicht im Praktikumstool angemeldet.",
            "NotExisting"
          )
      }
    }

  def getByCampusIds() =
    contextFrom(Update).asyncAction { request =>
      val map = valueOf(request.queryString)("map")

      for {
        text <- request.body.asText.toFuture
        campusIds = lines(text).map(_.toLowerCase)
        users <- abstractDao.getByCampusIds(campusIds)
      } yield {
        val byCampusId        = users.groupMapReduce(_.campusId.toLowerCase)(identity)((first, _) => first)
        val (notFound, found) = campusIds.partitionMap(id => byCampusId.get(id).toRight(id))
        val foundJs           =
          if (map.contains("systemId")) Json.toJson(found.map(_.systemId))
          else Json.toJson(found)

        ok(Json.obj("found" -> foundJs, "notFound" -> notFound))
      }
    }

  /** Expects one `lastname,firstname` per line. */
  def resolveStudentsByName() =
    contextFrom(Update).asyncAction { request =>
      for {
        text <- request.body.asText.toFuture
        names = lines(text).map { line =>
          val parts = line.split(",")
          (parts.head.trim, parts.last.trim)
        }
        students <- abstractDao.studentsByLastname(names.map(_._1))
      } yield {
        val byName              = students.groupBy(s => (s.lastname, s.firstname))
        val (unknown, known)    = names.partitionMap(name => byName.get(name).toRight(name))
        val (unique, ambiguous) = known.partition(_.size == 1)

        ok(
          Json.obj(
            "gmids"      -> unique.flatten.map(_.systemId).mkString(","),
            "duplicates" -> Json.toJson(ambiguous.flatten),
            "unknown"    -> Json.toJson(unknown.map((lastname, firstname) => s"$lastname,$firstname"))
          )
        )
      }
    }

  private def lines(text: String): List[String] = text.linesIterator.map(_.trim).filter(_.nonEmpty).toList

  def buddies(degree: UUID) =
    PartialSecureBlock(List(StudentRole)).asyncAction { request =>
      request.currentUser.toFuture.flatMap { user =>
        abstractDao.buddies(degree, Option.unless(user.isAuthorized(None, List(Admin)))(user.id))
      }.rawResult
    }

  def overview() =
    contextFrom(GetAll).asyncAction(_ => abstractDao.overview().rawResult)

  def people(status: List[String], degree: Option[UUID]) =
    contextFrom(GetAll).asyncAction(_ => findPeople(status, degree))

  def peopleFrom(course: String, status: List[String], degree: Option[UUID]) =
    restrictedContext(course)(GetAll).asyncAction(_ => findPeople(status, degree))

  private def findPeople(status: List[String], degree: Option[UUID]): Future[Result] =
    (for {
      status <- Future.fromTry(Try(status.map(LdapUserStatus(_).get)))
      people <- abstractDao.people(status, degree)
    } yield people).rawResult

  /** The students of every course the current user is related to. */
  def studentsFrom(course: String) =
    restrictedContext(course)(Get).asyncAction { request =>
      (for {
        user     <- request.currentUser.toFuture
        students <- abstractDao.studentsOf(
          user.courses,
          currentOnly = !user.isStaff && !user.isAuthorized(None, List(Admin))
        )
      } yield students).rawResult
    }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get    => PartialSecureBlock(List(Admin))
    case GetAll => PartialSecureBlock(List(Admin))
    case Update => PartialSecureBlock(List(Admin))
    case _      => PartialSecureBlock(List(God))
  }

  protected override def restrictedContext(
      restrictionId: String
  ): PartialFunction[Rule, SecureContext] = {
    case Get =>
      SecureBlock(
        restrictionId,
        List(CourseAssistant, CourseEmployee, CourseManager)
      )
    case GetAll => SecureBlock(restrictionId, List(CourseManager))
  }
}
