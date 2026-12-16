package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper.JsonParser
import controllers.helper.RequestOps
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import controllers.helper.Secured
import dao.AuthorityDao
import logger.AccessLoggingAction.log
import models.AuthorityProtocol
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import security.LWMRole._
import security.SecurityActionChain
import utils.Ops.OptionOps

@Singleton
final class AuthorityController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val securedAction: SecurityActionChain,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with Secured
    with SecureControllerContext
    with ResultOps
    with RequestOps
    with JsonParser {

  /** The authorities of the current user. */
  def own() =
    contextFrom(Get).asyncAction { request =>
      (for {
        user        <- request.currentUser.toFuture
        authorities <- authorityDao.ofUser(user.id)
      } yield authorities).rawResult
    }

  def allFrom(course: UUID) =
    restrictedContext(course.toString)(GetAll).asyncAction(_ => authorityDao.ofCourse(course).rawResult)

  def createFrom(course: UUID) =
    restrictedContext(course.toString)(Create).asyncAction(log { request =>
      (for {
        protocol <- Future.fromTry(parseJson[AuthorityProtocol](request))
        created  <- authorityDao.createInCourse(course, protocol.user, protocol.role)
      } yield created).rawCreated
    })

  def deleteFrom(course: UUID, id: UUID) =
    restrictedContext(course.toString)(Delete).asyncAction(log { _ =>
      authorityDao.deleteFromCourse(course, id).map(_.toUniqueEntity).jsonResult
    })

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case GetAll          => SecureBlock(restrictionId, List(CourseAssistant, CourseEmployee, CourseManager))
    case Create | Delete => SecureBlock(restrictionId, List(CourseManager))
    case _               => PartialSecureBlock(List(God))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get => PartialSecureBlock(List(StudentRole, EmployeeRole))
    case _   => PartialSecureBlock(List(God))
  }
}
