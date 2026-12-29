package service

import java.io.File
import java.time.Duration
import java.time.LocalDate
import java.time.LocalTime
import java.time.ZonedDateTime
import javax.inject.Inject
import javax.inject.Singleton

import scala.concurrent.Future
import scala.jdk.DurationConverters._
import scala.util.Failure
import scala.util.Success
import scala.util.Try

import org.apache.pekko.actor.ActorSystem
import dao.BlacklistDao
import play.api.Configuration
import play.api.Logging
import service.backup.BackupService

/** Runs every task once a day at its `localTime`. A missing, empty or invalid time switches the task off. */
@Singleton
final class DailyTasks @Inject() (
    system: ActorSystem,
    config: Configuration,
    backupService: BackupService,
    semesterService: SemesterService,
    blacklistApiService: BlacklistApiService,
    blacklistDao: BlacklistDao
) extends Logging {

  import system.dispatcher

  daily("backup")(backupService.backup(new File(setting("lwm.backup.path"))))
  daily("semester")(semesterService.createSemesters(yearOf("semester")))
  daily("blacklist")(
    blacklistApiService.fetchLegalHolidays(yearOf("blacklist")).flatMap(blacklistDao.createManyPartial)
  )

  private def setting(path: String) =
    config.getOptional[String](path).filter(_.nonEmpty).getOrElse(sys.error(s"$path is not set"))

  private def yearOf(name: String): Int =
    setting(s"lwm.$name.year") match {
      case "current" => LocalDate.now.getYear
      case "next"    => LocalDate.now.getYear + 1
    }

  private def daily(name: String)(task: => Future[Any]): Unit =
    config.getOptional[String](s"lwm.$name.localTime").filter(_.nonEmpty).foreach { time =>
      Try(LocalTime.parse(time)).fold(
        error => logger.error(s"$name is off, because its localTime is invalid", error),
        at => schedule(name, at, ZonedDateTime.now)(task)
      )
    }

  private def schedule(name: String, at: LocalTime, last: ZonedDateTime)(task: => Future[Any]): Unit = {
    val now  = ZonedDateTime.now
    val next = DailyTasks.next(if (last.isAfter(now)) last else now, at)
    system.scheduler.scheduleOnce(Duration.between(now, next).toScala) {
      schedule(name, at, next)(task)
      Future.delegate(task).onComplete {
        case Success(result) => logger.info(s"$name: $result")
        case Failure(error)  => logger.error(s"$name failed", error)
      }
    }: Unit
  }
}

object DailyTasks {

  /** The next moment at which clocks show `time`. If they skip it, it is an hour later. If they repeat it, the first. */
  def next(after: ZonedDateTime, time: LocalTime): ZonedDateTime = {
    val today = after.toLocalDate.atTime(time).atZone(after.getZone)
    if (today.isAfter(after)) today else after.toLocalDate.plusDays(1).atTime(time).atZone(after.getZone)
  }
}
