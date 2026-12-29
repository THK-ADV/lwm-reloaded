package service

import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.blocking
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import play.api.libs.mailer.Email
import play.api.libs.mailer.MailerClient
import play.api.Configuration

@Singleton
class MailerService @Inject() (config: Configuration, mailer: MailerClient)(implicit context: ExecutionContext) {
  private val sender    = config.get[String]("lwm.mail.sender")
  private val chunkSize = config.get[Int]("lwm.mail.chunkSize")

  def sendEmail(subject: String, body: String, bcc: Seq[String]): Future[Seq[String]] =
    Future(blocking {
      bcc.grouped(chunkSize).map(to => mailer.send(Email(subject, sender, bcc = to, bodyText = Some(body)))).toList
    })
}
