package benchmark

import java.lang.management.ManagementFactory
import java.nio.file.Files
import java.nio.file.Path
import java.time.LocalDate
import java.util.UUID

import scala.concurrent.duration._
import scala.concurrent.Await
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

import controllers.ReportCardEvaluationController
import dao._
import dao.helper.TableFilter.labworkFilter
import database._
import models._
import org.apache.commons.io.FileUtils
import play.api.Application
import service.backup.BackupService
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._

/**
 * Measures the write operations shared by all DAOs and the nightly backup. Point it at a disposable copy of
 * representative data, see README. Every write is measured on the labwork with the most report cards.
 */
object WriteBenchmark {

  import EndpointBenchmark.statements

  private lazy val runs = sys.env.get("BENCH_RUNS").fold(10)(_.toInt)

  def main(args: Array[String]): Unit = {
    val url = sys.env.getOrElse("BENCH_DB_URL", sys.error("set BENCH_DB_URL to a disposable database"))
    require(url.takeWhile(_ != '?').endsWith("_bench"), "the database name must end with _bench")
    val only   = args.headOption.map(_.r.unanchored)
    val source = EndpointBenchmark.dataSource(url)

    EndpointBenchmark.run(EndpointBenchmark.application(url, EndpointBenchmark.countingProxy(source))) { app =>
      val measure = new Measure(name => only.forall(_.matches(name)))
      writes(app, measure)
      if (only.forall(_.matches("backup"))) backup(app.injector.instanceOf(classOf[BackupService]))
    }
    source.close()
    sys.exit(0)
  }

  private def writes(app: Application, measure: Measure): Unit = {
    val cardDao       = app.injector.instanceOf(classOf[ReportCardEntryDao])
    val evaluationDao = app.injector.instanceOf(classOf[ReportCardEvaluationDao])
    val groupDao      = app.injector.instanceOf(classOf[GroupDao])
    val scheduleDao   = app.injector.instanceOf(classOf[ScheduleEntryDao])
    val blacklistDao  = app.injector.instanceOf(classOf[BlacklistDao])
    val roomDao       = app.injector.instanceOf(classOf[RoomDao])

    val labwork = await(
      cardDao.db.run(
        cardDao
          .filterValidOnly(_ => true)
          .filter(c => scheduleDao.tableQuery.filter(s => s.labwork === c.labwork && s.invalidated.isEmpty).exists)
          .groupBy(_.labwork)
          .map { case (id, cards) => (id, cards.length) }
          .sortBy { case (id, n) => (n.desc, id) }
          .result
          .head
      )
    )._1
    val course = await(cardDao.db.run(TableQuery[LabworkTable].filter(_.id === labwork).map(_.course).result.head))

    def cards  = cardDao.db.run(cardDao.withEntryTypes(List(labworkFilter(labwork))))
    def copies =
      cards.map(_.toList.map { c =>
        val id = UUID.randomUUID
        c.copy(entryTypes = c.entryTypes.map(_.copy(reportCardEntry = id, id = UUID.randomUUID)), id = id)
      })
    def groups =
      groupDao
        .get(List(labworkFilter(labwork)), atomic = false)
        .map(_.toList.collect { case g: Group => GroupDb(g.label, g.labwork, g.members, id = g.id) })
    def schedule =
      scheduleDao
        .get(List(labworkFilter(labwork)), atomic = false)
        .map(_.toList.collect {
          case s: ScheduleEntry =>
            ScheduleEntryDb(
              s.labwork,
              s.start.sqlTime,
              s.end.sqlTime,
              s.date.sqlDate,
              s.room,
              s.supervisor,
              s.group,
              id = s.id
            )
        })

    def invalidateCards() = cards.flatMap(cs => cardDao.invalidateMany(cs.map(_.id).toList))

    measure("create report cards")(for {
      fresh <- copies
      _     <- invalidateCards()
    } yield fresh)(cardDao.createMany(_).map(_.size))
    measure("update report cards")(cards.map(_.toList))(cardDao.updateMany(_).map(_.size))
    measure("invalidate report cards", (fresh: List[ReportCardEntryDb]) => cardDao.createMany(fresh))(copies)(_ =>
      invalidateCards().map(_.size)
    )

    measure("upsert evaluations")(
      evaluationDao
        .get(atomic = false)
        .map(_.take(2000).collect { case e: ReportCardEvaluation => ReportCardEvaluationController.toDb(e) })
    )(evaluationDao.createOrUpdateMany(_).map(_.size))

    measure("replace groups and schedule")(groups.zip(schedule)) {
      case (gs, ss) =>
        val ids = gs.map(_.id -> UUID.randomUUID).toMap
        for {
          _ <- scheduleDao.deleteSchedule(course, labwork)
          _ <- groupDao.createMany(gs.map(g => g.copy(id = ids(g.id))))
          _ <- scheduleDao.createMany(ss.map(s => s.copy(group = ids(s.group), id = UUID.randomUUID)))
        } yield gs.size + ss.size
    }

    val holidays = (0 until 12).toList.map(i => LocalDate.of(1999, 1, 1).plusDays(i))
    measure("create holidays, all new")(
      blacklistDao
        .get(List(b => b.date <= holidays.last.sqlDate))
        .flatMap(old => blacklistDao.invalidateMany(old.map(_.id).toList))
        .map(_ => holidays.map(BlacklistDb.entireDay("benchmark", _, global = true)))
    )(blacklistDao.createManyPartial(_).map(_.count(_.isSuccess)))
    measure("create holidays, all existing")(
      Future.successful(holidays.map(BlacklistDb.entireDay("benchmark", _, global = true)))
    )(blacklistDao.createManyPartial(_).map(_.count(_.isFailure)))

    def newRoom = RoomDb(UUID.randomUUID.toString, "", 1)
    measure("create one")(Future.successful(newRoom))(roomDao.create(_).map(_ => 1))
    measure("update one")(roomDao.create(newRoom))(r => roomDao.update(r.copy(capacity = 2)).map(_ => 1))
    measure("invalidate one")(roomDao.create(newRoom))(r => roomDao.invalidate(r.id).map(_ => 1))
  }

  private class Measure(selected: String => Boolean) {
    private val threads = ManagementFactory.getThreadMXBean.asInstanceOf[com.sun.management.ThreadMXBean]

    /** Only `operation` is timed. `restore` gets the prepared value and brings the data back for the next run. */
    def apply[A](name: String, restore: A => Future[Any] = (_: A) => Future.unit)(prepare: => Future[A])(
        operation: A => Future[Int]
    ): Unit =
      if (selected(name)) {
        val samples = (0 until runs + runs / 2).map { _ =>
          val input  = await(prepare)
          val before = threads.getTotalThreadAllocatedBytes
          val start  = System.nanoTime
          statements.set(0)
          val entities  = await(operation(input))
          val millis    = (System.nanoTime - start) / 1e6
          val sql       = statements.get
          val allocated = threads.getTotalThreadAllocatedBytes - before
          await(restore(input))
          (millis, sql, allocated / 1024, entities)
        }
        val measured                           = samples.takeRight(runs).sortBy(_._1)
        val (millis, sql, allocated, entities) = measured(runs / 2)
        println(
          f"$name%-34s median $millis%9.1f ms  max ${measured.last._1}%9.1f ms  n $runs%3d  alloc $allocated%8d KB  " +
            f"sql $sql%6d  entities $entities%5d"
        )
      }
  }

  /** Live memory is sampled after a full collection, so garbage does not count. */
  private def backup(service: BackupService): Unit = {
    val memory = ManagementFactory.getMemoryMXBean

    def live = {
      System.gc()
      memory.getHeapMemoryUsage.getUsed / 1024 / 1024
    }

    val directory = sys.env.get("BENCH_BACKUP").fold(Files.createTempDirectory("lwm-backup-bench-"))(Path.of(_))
    def run()     = service.backup(directory.toFile, shouldOverride = true)
    try {
      await(run())
      Thread.sleep(1100) // the folder is named by second
      val start  = System.nanoTime
      val files  = await(run())
      val millis = (System.nanoTime - start) / 1e6
      val size   = files.map(_.length).sum / 1024 / 1024

      Thread.sleep(1100)
      val idle   = live
      val future = run()
      var peak   = 0L
      while (!future.isCompleted) {
        peak = peak.max(live)
        Thread.sleep(100) // collecting without a pause would starve the backup
      }
      await(future)
      println(
        f"${"backup"}%-34s once   $millis%9.1f ms  files ${files.size}  $size MB  peak live heap +${peak - idle} MB"
      )
    } finally if (!sys.env.contains("BENCH_BACKUP")) FileUtils.deleteDirectory(directory.toFile)
  }

  private def await[A](f: Future[A]): A = Await.result(f, 10.minutes)
}
