package controllers

import java.util.UUID
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.helper.JsonParser
import controllers.helper.ResultOps
import controllers.helper.SecureControllerContext
import controllers.helper.Secured
import dao.AuthorityDao
import dao.LabworkScope
import dao.ReportCardEntryDao
import play.api.libs.json.Json
import play.api.libs.json.Reads
import play.api.mvc.AbstractController
import play.api.mvc.ControllerComponents
import security.LWMRole.CourseManager
import security.LWMRole.God
import security.SecurityActionChain
import service.MailerService

@Singleton
class MailController @Inject() (
    cc: ControllerComponents,
    mailerService: MailerService,
    reportCardEntryDao: ReportCardEntryDao,
    val authorityDao: AuthorityDao,
    val securedAction: SecurityActionChain,
    implicit val context: ExecutionContext
) extends AbstractController(cc)
    with Secured
    with SecureControllerContext
    with JsonParser
    with ResultOps {

  private case class SimpleMailProtocol(subject: String, body: String, bcc: Seq[String])

  private implicit val reads: Reads[SimpleMailProtocol] = Json.reads[SimpleMailProtocol]

  def sendMailWithBody(course: String) =
    restrictedContext(course)(Create).asyncAction { request =>
      val result = for {
        protocol <- Future.fromTry(parseJson(request)(using reads))
        ids      <- mailerService.sendEmail(protocol.subject, protocol.body, protocol.bcc)
      } yield (protocol.bcc, ids)

      result.jsonResult(t => makeOk(t._1, t._2))
    }

  def sendMailToAttendeesOf(course: String, labwork: UUID) =
    restrictedContext(course)(Create).asyncAction { request =>
      val result = for {
        protocol     <- Future.fromTry(parseJson(request)(using reads))
        header       <- reportCardEntryDao.db.run(LabworkScope.header(UUID.fromString(course), labwork))
        studentMails <- reportCardEntryDao.attendeeEmailAddressesOf(labwork)
        recipients = studentMails ++ protocol.bcc
        ids <- mailerService.sendEmail(
          s"[${header.label} ${header.semester}] ${protocol.subject}",
          protocol.body,
          recipients
        )
      } yield (recipients, ids)

      result.jsonResult(t => makeOk(t._1, t._2))
    }

  private def makeOk(recipients: Seq[String], ids: Seq[String]) =
    Ok(
      Json.obj(
        "ids" -> ids.map(i => s"Email $i send"),
        "bcc" -> recipients
      )
    )

  protected override def restrictedContext(restrictionId: String): PartialFunction[Rule, SecureContext] = {
    case Create => SecureBlock(restrictionId, List(CourseManager))
    case _      => PartialSecureBlock(List(God))
  }

  protected override def contextFrom: PartialFunction[Rule, SecureContext] = forbiddenAction()
}
