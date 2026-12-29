package controllers.serviceResource

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper.JsonParser
import controllers.helper.RequestOps
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import dao.LwmServiceDao
import play.api.libs.functional.syntax._
import play.api.libs.json._
import play.api.libs.json.Reads
import play.api.mvc.AbstractController
import play.api.mvc.AnyContent
import play.api.mvc.ControllerComponents
import play.api.mvc.Request
import play.api.mvc.Result
import security.LWMRole.Admin
import security.LWMRole.CourseEmployee
import security.LWMRole.CourseManager
import security.LWMRole.God
import security.SecurityActionChain

final class LwmServiceController @Inject() (
    cc: ControllerComponents,
    val securedAction: SecurityActionChain,
    val serviceDao: LwmServiceDao,
    implicit val executionContext: ExecutionContext
) extends AbstractController(cc)
    with RequestOps
    with SecureControllerContext
    with ResultOps
    with JsonParser {

  def insertStudentToGroup(course: UUID) =
    restrictedContext(course)(Create).asyncAction { request =>
      changed[GroupChangeRequest](request) { r =>
        serviceDao.insertStudentToGroup(course, r.student, r.labwork, r.group)
      }
    }

  def removeStudentFromGroup(course: UUID) =
    restrictedContext(course)(Delete).asyncAction { request =>
      parseJson[GroupChangeRequest](request).flatMap { r =>
        // The marks go with the membership.
        exceptOwn(request, r.student)(
          serviceDao
            .removeStudentFromGroup(course, r.student, r.labwork, r.group)
            .map(n => ok(Json.obj("reportCardEntries" -> n)))
        )
      }
    }

  def moveStudentToGroup(course: UUID) =
    restrictedContext(course)(Update).asyncAction { request =>
      changed[GroupMovingRequest](request) { r =>
        serviceDao.moveStudentToGroup(course, r.student, r.labwork, r.srcGroup, r.destGroup)
      }
    }

  def evaluateExplicit(course: UUID) =
    restrictedContext(course)(Create).asyncAction { request =>
      parseJson[ExplicitEvaluationRequest](request).flatMap { r =>
        exceptOwn(request, r.student)(
          serviceDao
            .evaluateExplicit(course, r.student, r.labwork, r.group, r.kind)
            .map(n => ok(Json.obj("evaluations" -> n)))
        )
      }
    }

  private def exceptOwn(request: Request[AnyContent], student: UUID)(result: => Future[Result]): Future[Result] =
    if (request.currentUser.exists(_.id != student)) result
    else Future.successful(Forbidden(Json.obj("message" -> "nobody decides on their own result")))

  def mergeUsers() =
    contextFrom(Update).asyncAction { request =>
      (for {
        (origin, drop) <- parseJson(request)(using (__ \ "origin").read[UUID].and((__ \ "drop").read[UUID]).tupled)
        res            <- serviceDao.mergeUser(origin, drop)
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

  /** Answers with the number of changed report card entries. */
  private def changed[A: Reads](request: Request[AnyContent])(f: A => Future[Int]): Future[Result] =
    parseJson[A](request).flatMap(f).map(n => ok(Json.obj("reportCardEntries" -> n)))

  protected override def restrictedContext(restrictionId: UUID): PartialFunction[Rule, SecureContext] = {
    case Update          => SecureBlock(restrictionId, List(CourseEmployee, CourseManager))
    case Create | Delete => SecureBlock(restrictionId, List(CourseManager))
    case _               => PartialSecureBlock(List(God))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Update => PartialSecureBlock(List(Admin))
    case Get    => PartialSecureBlock(List(Admin))
  }
}
