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
        else Future.successful(Forbidden(Json.obj("message" -> "Insufficient permissions")))
      }
    }

  private def buddyHint(labwork: UUID, student: UUID, buddy: String): Future[Result] =
    userDao
      .buddy(student, buddy, labwork)
      .map {
        case Some((campusId, true))  => s"$campusId hat Dich ebenfalls referenziert."
        case Some((campusId, false)) =>
          s"$campusId muss Dich ebenfalls referenzieren, ansonsten wird dieser Partnerwunsch nicht berücksichtigt."
        case None => s"$buddy existiert nicht oder hat sich noch nicht im Praktikumstool angemeldet."
      }
      .map(hint => Json.obj("message" -> s"Dein Partner $hint"))
      .jsonResult

  def buddies(degree: UUID) =
    PartialSecureBlock(List(StudentRole)).asyncAction { request =>
      request.currentUser.toFuture.flatMap { user =>
        userDao.buddies(degree, Option.unless(user.isAuthorized(None, List(Admin)))(user.id))
      }.rawResult
    }

  def get(id: UUID) = contextFrom(Get).asyncAction(_ => userDao.getSingle(id).jsonResult(id.toString))

  def overview() =
    contextFrom(GetAll).asyncAction(_ => userDao.overview().rawResult)

  def people(status: List[String]) =
    contextFrom(GetAll).asyncAction(_ => findPeople(status, None))

  def peopleFrom(course: UUID, status: List[String], degree: Option[UUID]) =
    restrictedContext(course)(GetAll).asyncAction(_ => findPeople(status, degree))

  private def findPeople(status: List[String], degree: Option[UUID]): Future[Result] =
    (for {
      status <- Future.fromTry(Try(status.map(UserStatus(_))))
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
