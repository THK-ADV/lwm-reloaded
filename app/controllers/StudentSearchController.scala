package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Try

import controllers.helper.RequestOps
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import controllers.helper.Secured
import dao.AuthorityDao
import models.LabworkAtom
import play.api.libs.json.Json
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import security.LWMRole.EmployeeRole
import security.LWMRole.StudentRole
import security.SecurityActionChain
import service.StudentSearchService
import controllers.AnnotationController.annotationLikeWrites

@Singleton
final class StudentSearchController @Inject() (
    cc: ControllerComponents,
    val securedAction: SecurityActionChain,
    val authorityDao: AuthorityDao,
    val service: StudentSearchService,
    implicit val ctx: ExecutionContext
) extends AbstractController(cc)
    with Secured
    with SecureControllerContext
    with ResultOps
    with RequestOps {

  def dashboard(student: String) =
    contextFrom(GetAll).asyncAction { request =>
      import utils.Ops.OptionOps

      (for {
        systemId  <- Future.fromTry(request.systemId.toTry("No User ID found in request"))
        studentId <- Future.fromTry(Try(UUID.fromString(student)))
        board     <- service.dashboard(systemId, studentId)
      } yield board).jsonResult {
        case (user, semester, reportCards) =>
          Ok(
            Json.obj(
              "user"     -> user,
              "semester" -> semester,
              "courses"  -> reportCards.map {
                case (course, content) =>
                  Json.obj(
                    "course"   -> Json.toJson(course),
                    "labworks" -> content.map {
                      case (labwork, reportCardEntryData, evals) =>
                        Json.obj(
                          "labwork"           -> Json.toJson(labwork)(using LabworkAtom.writes),
                          "reportCardEntries" -> reportCardEntryData.map {
                            case (e, as, rs) =>
                              Json.obj(
                                "reportCardEntry" -> Json.toJson(e),
                                "annotations"     -> Json.toJson(as),
                                "reschedules"     -> Json.toJson(rs)
                              )
                          },
                          "evals" -> evals
                        )
                    }
                  )
              }
            )
          )
      }
    }

  protected override def restrictedContext(restrictionId: String) =
    forbiddenAction()

  protected override def contextFrom = {
    case GetAll => PartialSecureBlock(List(StudentRole, EmployeeRole))
  }
}
