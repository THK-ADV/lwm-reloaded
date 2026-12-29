package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import dao._
import database.CourseDb
import database.CourseTable
import models.CourseLike
import models.CourseProtocol
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.ControllerComponents
import security.LWMRole._
import security.SecurityActionChain
import utils.Ops.OptionOps
import slick.dbio.DBIO

@Singleton
final class CourseController @Inject() (
    cc: ControllerComponents,
    val abstractDao: CourseDao,
    val authorityDao: AuthorityDao,
    val securedAction: SecurityActionChain
) extends AbstractCRUDController[CourseProtocol, CourseTable, CourseDb, CourseLike](cc) {

  import scala.concurrent.ExecutionContext.Implicits.global

  import utils.date.DateTimeOps.LocalDateTimeConverter

  protected implicit override val writes: Writes[CourseLike] = CourseLike.writes

  protected implicit override val reads: Reads[CourseProtocol] = CourseProtocol.reads

  override def create(secureContext: SecureContext = contextFrom(Create)) =
    secureContext.asyncAction { implicit request =>
      parsed(
        None,
        course =>
          abstractDao
            .transaction(abstractDao.createQuery(course).zip(authorityDao.createAssociatedAuthorities(course)))
            .map(_._1)
      ).created
    }

  /** A new lecturer takes over the course manager grant of the previous one. */
  def updateFrom(id: UUID) =
    restrictedContext(id)(Update).asyncAction { implicit request =>
      parsed(
        Some(id),
        course =>
          abstractDao.transaction(for {
            previous <- abstractDao.replaceLecturerQuery(course.id, course.lecturer)
            _        <- previous.fold(DBIO.successful(()))(
              authorityDao.transferCourseManagerQuery(course.id, _, course.lecturer)
            )
            updated <- abstractDao.updateQuery(course)
          } yield updated)
      ).jsonResult
    }

  protected override def responseModel(saved: CourseDb) = abstractDao.getSingle(saved.id).flatMap(_.toFuture)

  protected override def toDbModel(protocol: CourseProtocol, existingId: Option[UUID]): CourseDb =
    CourseDb(
      protocol.label,
      protocol.description,
      protocol.abbreviation,
      protocol.lecturer,
      protocol.semesterIndex,
      LocalDateTime.now.timestamp,
      existingId.getOrElse(UUID.randomUUID)
    )

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get    => PartialSecureBlock(List(EmployeeRole, StudentRole))
    case GetAll => PartialSecureBlock(List(EmployeeRole))
    case Create => PartialSecureBlock(List(Admin))
    case Delete => PartialSecureBlock(List(God))
  }

  protected override def restrictedContext(restrictionId: UUID): PartialFunction[Rule, SecureContext] = {
    case Update => SecureBlock(restrictionId, List(CourseManager))
    case _      => PartialSecureBlock(List(God))
  }
}
