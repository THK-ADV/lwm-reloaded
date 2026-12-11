package di

import javax.inject.Inject
import javax.inject.Provider

import scala.concurrent.ExecutionContext

import play.api.libs.mailer.MailerClient
import play.api.Configuration
import service.MailerService

class MailerServiceProvider @Inject() (
    config: Configuration,
    mailerClient: MailerClient,
    executionContext: ExecutionContext
) extends Provider[MailerService] {

  lazy val get = {
    val sender    = config.getOptional[String]("lwm.mail.sender")
    val chunkSize = config.getOptional[Int]("lwm.mail.chunkSize")

    new MailerService(sender, chunkSize, mailerClient, executionContext)
  }
}
