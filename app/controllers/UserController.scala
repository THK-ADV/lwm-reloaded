package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Try

import controllers.helper._
import dao.UserDao
import database.helper.UserStatus
import database.UserDb
import models._
import models.helper.Allowed
import models.helper.Almost
import models.helper.Denied
import models.helper.NotExisting
import play.api.libs.json._
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import play.api.mvc.Result
import security.LWMRole._
import security.SecurityActionChain

@Singleton
final class UserController @Inject() (
    cc: ControllerComponents,
    userDao: UserDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with SecureControllerContext
    with ResultOps
    with RequestOps {

  import utils.Ops._

  def createFromToken() =
    securedAction.authorizationAction.async { request =>
      val result = for {
        token <- request.userToken.toFuture
        login <- userDao.login(token.profile)
      } yield {
        val (user, authorities) = login
        Json.toJson(user).as[JsObject] + ("authorities" -> Json.parse(authorities.value))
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
    userDao.buddyResult(student, buddy, labwork).map { result =>
      def hint(status: String, partner: Option[User], message: String, kind: String = result.toString) =
        ok(
          Json.obj(
            "status"  -> status,
            "type"    -> kind,
            "buddy"   -> partner.map(b => Json.obj("id" -> b.id, "campusId" -> b.campusId)),
            "message" -> s"Dein Partner $message"
          )
        )

      result match {
        case Allowed(b) =>
          hint("OK", Some(b), s"${b.campusId} hat Dich ebenfalls referenziert.")
        case Almost(b) =>
          hint(
            "OK",
            Some(b),
            s"${b.campusId} muss Dich ebenfalls referenzieren, ansonsten wird dieser Partnerwunsch nicht berücksichtigt."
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

  def getByCampusIds(map: Option[String]) =
    contextFrom(Update).asyncAction { request =>
      for {
        text <- request.body.asText.toFuture
        campusIds = lines(text).map(_.toLowerCase(java.util.Locale.ROOT))
        users <- userDao.getByCampusIds(campusIds)
      } yield {
        val byCampusId = users.groupBy(_.campusId.toLowerCase(java.util.Locale.ROOT)).collect {
          case (id, Seq(user)) => id -> user
        }
        val (notFound, found) = campusIds.partitionMap(id => byCampusId.get(id).toRight(id))
        val foundJs           =
          if (map.contains("campusId")) Json.toJson(found.map(_.campusId))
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
        students <- userDao.studentsByLastname(names.map(_._1))
      } yield {
        val byName           = students.groupBy(s => (s.lastname, s.firstname))
        val (unknown, known) = names.partitionMap(name =>
          byName.get(name).filter(_.exists(u => UserDb.hasCampusId(u.campusId))).toRight(name)
        )
        val (unique, ambiguous) = known.partition(_.size == 1)

        ok(
          Json.obj(
            "campusIds"  -> unique.flatten.map(_.campusId).mkString(","),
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
        userDao.buddies(degree, Option.unless(user.isAuthorized(None, List(Admin)))(user.id))
      }.rawResult
    }

  def get(id: UUID) = contextFrom(Get).asyncAction(_ => userDao.getSingle(id).jsonResult(id.toString))

  def overview() =
    contextFrom(GetAll).asyncAction(_ => userDao.overview().rawResult)

  def people(status: List[String], degree: Option[UUID]) =
    contextFrom(GetAll).asyncAction(_ => findPeople(status, degree))

  def peopleFrom(course: UUID, status: List[String], degree: Option[UUID]) =
    restrictedContext(course)(GetAll).asyncAction(_ => findPeople(status, degree))

  private def findPeople(status: List[String], degree: Option[UUID]): Future[Result] =
    (for {
      status <- Future.fromTry(Try(status.map(UserStatus(_).get)))
      people <- userDao.people(status, degree)
    } yield people).rawResult

  /** The students of every course the current user is related to. */
  def studentsFrom(course: UUID) =
    restrictedContext(course)(Get).asyncAction { request =>
      (for {
        user     <- request.currentUser.toFuture
        students <- userDao.studentsOf(
          user.courses,
          currentOnly = !user.isStaff && !user.isAuthorized(None, List(Admin))
        )
      } yield students).rawResult
    }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case _ => PartialSecureBlock(List(Admin))
  }

  protected override def restrictedContext(restrictionId: UUID): PartialFunction[Rule, SecureContext] = {
    case Get    => SecureBlock(restrictionId, List(CourseAssistant, CourseEmployee, CourseManager))
    case GetAll => SecureBlock(restrictionId, List(CourseManager))
  }
}
