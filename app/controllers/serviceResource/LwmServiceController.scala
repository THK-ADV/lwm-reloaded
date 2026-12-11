package controllers.serviceResource

import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure
import scala.util.Success
import scala.util.Try

import controllers.helper.JsonParser
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import controllers.helper.Secured
import dao.AuthorityDao
import dao.LwmServiceDao
import database.GroupMembership
import play.api.libs.json.Json
import play.api.libs.json.OWrites
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import play.api.mvc.Result
import security.LWMRole.Admin
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.LWMRole.God
import security.SecurityActionChain

final class LwmServiceController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val securedAction: SecurityActionChain,
    val serviceDao: LwmServiceDao,
    implicit val executionContext: ExecutionContext
) extends AbstractController(cc)
    with Secured
    with SecureControllerContext
    with ResultOps
    with JsonParser {

  private implicit def membershipWrites: OWrites[GroupMembership] = Json.writes[GroupMembership]

  def insertStudentToGroup(course: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      mapJson(parseJson[GroupChangeRequest](request))(insertIntoGroup)
    }

  def removeStudentFromGroup(course: String) =
    restrictedContext(course)(Delete).asyncAction { request =>
      mapJson(parseJson[GroupChangeRequest](request))(removeFromGroup)
    }

  def moveStudentToGroup(course: String) =
    restrictedContext(course)(Update).asyncAction { request =>
      mapJson(parseJson[GroupMovingRequest](request))(moveToGroup)
    }

  def evaluateExplicit(course: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      mapJson(parseJson[ExplicitEvaluationRequest](request))(evalExplicit)
    }

  def mergeUsers() =
    contextFrom(Update).asyncAction { request =>
      (for {
        json   <- Future.fromTry(unwrap(request))
        origin <- Future.fromTry(asTry(string(json.\("origin"))))
        drop   <- Future.fromTry(asTry(string(json.\("drop"))))
        res    <- serviceDao.mergeUser(origin, drop)
      } yield res).jsonResult
    }

  def duplicateUsers() =
    contextFrom(Get).asyncAction { _ =>
      serviceDao.duplicateStudents().jsonResult
    }

  def usersWithoutRegistrationId() =
    contextFrom(Get).asyncAction { _ =>
      serviceDao.usersWithoutRegistrationId().jsonResult
    }

  private def insertIntoGroup(request: GroupChangeRequest): Future[Result] =
    serviceDao.insertStudentToGroup(request.student, request.labwork, request.group).jsonResult {
      case (membership, app, cards, _) =>
        ok(
          "labworkApplication" -> Json.toJson(app),
          "membership"         -> Json.toJson(membership),
          "reportCardEntries"  -> Json.toJson(cards)
        )
    }

  private def removeFromGroup(request: GroupChangeRequest): Future[Result] =
    serviceDao.removeStudentFromGroup(request.student, request.labwork, request.group).jsonResult {
      case (groupDeleted, deleteApp, deletedCards) =>
        ok(
          "changedMembership"  -> Json.toJson(groupDeleted),
          "labworkApplication" -> Json.toJson(deleteApp),
          "reportCardEntries"  -> Json.toJson(deletedCards)
        )
    }

  private def moveToGroup(request: GroupMovingRequest): Future[Result] =
    serviceDao.moveStudentToGroup(request.student, request.labwork, request.srcGroup, request.destGroup).jsonResult {
      case (groupDeleted, newMembership, _, _, updatedCards) =>
        ok(
          "changedMembership"        -> Json.toJson(groupDeleted),
          "newMembership"            -> Json.toJson(newMembership),
          "updatedReportCardEntries" -> Json.toJson(updatedCards)
        )
    }

  private def evalExplicit(request: ExplicitEvaluationRequest): Future[Result] =
    serviceDao.evaluateExplicit(request.student, request.labwork, request.group, request.kind).jsonResult {
      case (evals, group) =>
        ok(
          "evals" -> Json.toJson(evals),
          "group" -> Json.toJson(group)
        )
    }

  private def mapJson[A](json: Try[A])(f: A => Future[Result]): Future[Result] =
    json match {
      case Success(r) =>
        f(r)
      case Failure(e) =>
        badRequest.andThen(Future.successful)(e)
    }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Update          => SecureBlock(restrictionId, List(CourseEmployee, CourseManager))
    case Create | Delete => SecureBlock(restrictionId, List(CourseManager))
    case _               => PartialSecureBlock(List(God))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Update => PartialSecureBlock(List(Admin))
    case Get    => PartialSecureBlock(List(Admin))
  }
}
