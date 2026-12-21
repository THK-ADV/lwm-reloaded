package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.util.Failure
import scala.util.Try

import dao._
import database.CourseDb
import database.CourseTable
import logger.AccessLoggingAction.log
import models.CourseLike
import models.CourseProtocol
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole._
import security.SecurityActionChain
import slick.dbio.DBIO

object CourseController {
  lazy val labelAttribute         = "label"
  lazy val abbreviationAttribute  = "abbreviation"
  lazy val lecturerAttribute      = "lecturer"
  lazy val semesterIndexAttribute = "semesterIndex"
}

@Singleton
final class CourseController @Inject() (
    cc: ControllerComponents,
    val abstractDao: CourseDao,
    val authorityDao: AuthorityDao,
    val securedAction: SecurityActionChain
) extends AbstractCRUDController[CourseProtocol, CourseTable, CourseDb, CourseLike](cc) {

  import scala.concurrent.ExecutionContext.Implicits.global

  import CourseController._
  import dao.CourseDao._
  import utils.date.DateTimeOps.LocalDateTimeConverter

  protected implicit override val writes: Writes[CourseLike] = CourseLike.writes

  protected implicit override val reads: Reads[CourseProtocol] = CourseProtocol.reads

  override def create(secureContext: SecureContext = contextFrom(Create)) =
    secureContext.asyncAction { implicit request =>
      parsed(
        None,
        course =>
          abstractDao
            .zip(
              abstractDao.createQuery(course),
              authorityDao.createAssociatedAuthorities(course)
            )
            .map(_._1)
      ).created
    }

  /** A new lecturer takes over the course manager grant of the previous one. */
  def updateFrom(id: String) =
    restrictedContext(id)(Update).asyncAction(log { implicit request =>
      id.uuidF
        .flatMap(uuid =>
          parsed(
            Some(uuid),
            course =>
              abstractDao.transaction(for {
                previous <- abstractDao.replaceLecturerQuery(course.id, course.lecturer)
                _        <- previous.fold(DBIO.successful(()))(
                  authorityDao.transferCourseManagerQuery(course.id, _, course.lecturer)
                )
                updated <- abstractDao.updateQuery(course)
              } yield updated)
          )
        )
        .jsonResult
    })

  protected override def toDbModel(protocol: CourseProtocol, existingId: Option[UUID]): CourseDb =
    CourseDb(
      protocol.label,
      protocol.description,
      protocol.abbreviation,
      protocol.lecturer,
      protocol.semesterIndex,
      LocalDateTime.now.timestamp,
      None,
      existingId.getOrElse(UUID.randomUUID)
    )

  protected override def makeTableFilter(attribute: String, value: String): Try[TableFilterPredicate] =
    (attribute, value) match {
      case (`labelAttribute`, l)         => l.makeLabelEqualsFilter
      case (`abbreviationAttribute`, a)  => a.makeAbbrevFilter
      case (`semesterIndexAttribute`, s) => s.int.map(semesterIndexFilter)
      case (`lecturerAttribute`, l)      => l.makeUserFilter
      case _                             => Failure(new Throwable(s"Unknown attribute $attribute"))
    }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get    => PartialSecureBlock(List(EmployeeRole, StudentRole))
    case GetAll => PartialSecureBlock(List(EmployeeRole))
    case Create => PartialSecureBlock(List(Admin))
    case Delete => PartialSecureBlock(List(God))
  }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Update => SecureBlock(restrictionId, List(CourseManager))
    case _      => PartialSecureBlock(List(God))
  }
}
