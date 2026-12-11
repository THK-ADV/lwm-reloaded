package controllers

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.util.Failure
import scala.util.Try

import dao._
import database.LabworkDb
import database.LabworkTable
import models._
import play.api.libs.json.Reads
import play.api.libs.json.Writes
import play.api.mvc.Action
import play.api.mvc.AnyContent
import play.api.mvc.ControllerComponents
import security.LWMRole._
import security.SecurityActionChain

object LabworkController {
  lazy val labelAttribute        = "label"
  lazy val degreeAttribute       = "degree"
  lazy val semesterAttribute     = "semester"
  lazy val courseAttribute       = "course"
  lazy val subscribableAttribute = "subscribable"
  lazy val publishedAttribute    = "published"
}

@Singleton
final class LabworkController @Inject() (
    cc: ControllerComponents,
    val authorityDao: AuthorityDao,
    val abstractDao: LabworkDao,
    val securedAction: SecurityActionChain
) extends AbstractCRUDController[LabworkProtocol, LabworkTable, LabworkDb, LabworkLike](cc) {

  import controllers.LabworkController._

  protected implicit override val writes: Writes[LabworkLike] = LabworkLike.writes

  protected implicit override val reads: Reads[LabworkProtocol] = LabworkProtocol.reads

  def allWithDegree(degree: String): Action[AnyContent] =
    contextFrom(GetAll).asyncAction { request =>
      all(NonSecureBlock)(request.appending(degreeAttribute -> Seq(degree)))
    }

  def createFrom(course: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      create(NonSecureBlock)(request)
    }

  def updateFrom(course: String, id: String) =
    restrictedContext(course)(Update).asyncAction { request =>
      update(id, NonSecureBlock)(request)
    }

  def allFrom(course: String): Action[AnyContent] =
    restrictedContext(course)(GetAll).asyncAction { request =>
      all(NonSecureBlock)(request.appending(courseAttribute -> Seq(course)))
    }

  def getFrom(course: String, id: String): Action[AnyContent] =
    restrictedContext(course)(Get).asyncAction { request =>
      get(id, NonSecureBlock)(request)
    }

  def invalidateFrom(course: String, id: String): Action[AnyContent] =
    restrictedContext(course)(Delete).asyncAction { request =>
      invalidate(id, NonSecureBlock)(request)
    }

  protected override def makeTableFilter(attribute: String, value: String): Try[TableFilterPredicate] = {
    import LabworkController._
    import dao.LabworkDao._

    (attribute, value) match {
      case (`labelAttribute`, l)        => l.makeLabelEqualsFilter
      case (`degreeAttribute`, d)       => d.uuid.map(degreeFilter)
      case (`semesterAttribute`, s)     => s.uuid.map(semesterFilter)
      case (`courseAttribute`, c)       => c.uuid.map(courseFilter)
      case (`subscribableAttribute`, s) => s.boolean.map(subscribableFilter)
      case (`publishedAttribute`, p)    => p.boolean.map(publishedFilter)
      case _                            => Failure(new Throwable(s"Unknown attribute $attribute"))
    }
  }

  protected override def toDbModel(protocol: LabworkProtocol, existingId: Option[UUID]): LabworkDb = {
    import utils.date.DateTimeOps.LocalDateTimeConverter
    LabworkDb(
      protocol.label,
      protocol.description,
      protocol.semester,
      protocol.course,
      protocol.degree,
      protocol.subscribable,
      protocol.published,
      LocalDateTime.now.timestamp,
      None,
      existingId.getOrElse(UUID.randomUUID)
    )
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = {
    case Get | GetAll => PartialSecureBlock(List(StudentRole))
    case _            => PartialSecureBlock(List(God))
  }

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Create | Update => SecureBlock(restrictionId, List(CourseManager))
    case GetAll | Get    => SecureBlock(restrictionId, List(CourseAssistant, CourseManager, CourseEmployee))
    case Delete          => PartialSecureBlock(List(God))
  }
}
