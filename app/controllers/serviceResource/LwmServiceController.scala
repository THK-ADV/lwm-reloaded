package controllers.serviceResource

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper.JsonParser
import controllers.helper.RequestOps
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import controllers.helper.Secured
import dao.AuthorityDao
import dao.LwmServiceDao
import play.api.libs.json.Json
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
    val authorityDao: AuthorityDao,
    val securedAction: SecurityActionChain,
    val serviceDao: LwmServiceDao,
    implicit val executionContext: ExecutionContext
) extends AbstractController(cc)
    with RequestOps
    with Secured
    with SecureControllerContext
    with ResultOps
    with JsonParser {

  def insertStudentToGroup(course: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      changed[GroupChangeRequest](request)("reportCardEntries") { r =>
        serviceDao.insertStudentToGroup(UUID.fromString(course), r.student, r.labwork, r.group)
      }
    }

  def removeStudentFromGroup(course: String) =
    restrictedContext(course)(Delete).asyncAction { request =>
      changed[GroupChangeRequest](request)("reportCardEntries") { r =>
        serviceDao.removeStudentFromGroup(UUID.fromString(course), r.student, r.labwork, r.group)
      }
    }

  def moveStudentToGroup(course: String) =
    restrictedContext(course)(Update).asyncAction { request =>
      changed[GroupMovingRequest](request)("reportCardEntries") { r =>
        serviceDao.moveStudentToGroup(UUID.fromString(course), r.student, r.labwork, r.srcGroup, r.destGroup)
      }
    }

  def evaluateExplicit(course: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      Future.fromTry(parseJson[ExplicitEvaluationRequest](request)).flatMap { r =>
        if (request.currentUser.exists(_.id != r.student))
          serviceDao
            .evaluateExplicit(UUID.fromString(course), r.student, r.labwork, r.group, r.kind)
            .jsonResult(n => ok(Json.obj("evaluations" -> n)))
        else Future.successful(Forbidden)
      }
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

  /** Answers with the number of changed `items`. */
  private def changed[A: Reads](request: Request[AnyContent])(items: String)(f: A => Future[Int]): Future[Result] =
    Future.fromTry(parseJson[A](request)).flatMap(f).jsonResult(n => ok(Json.obj(items -> n)))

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
