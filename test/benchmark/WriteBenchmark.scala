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

import dao._
import database._
import org.apache.commons.io.FileUtils
import play.api.Application
import service.backup.BackupService
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._

/**
 * Measures the write operations shared by all DAOs and the nightly backup. Point it at a disposable copy of
 * representative data, see README. The endpoints measure the other writes.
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
    val blacklistDao = app.injector.instanceOf(classOf[BlacklistDao])
    val roomDao      = app.injector.instanceOf(classOf[RoomDao])

    val holidays = (0 until 12).toList.map(i => LocalDate.of(1999, 1, 1).plusDays(i))
    measure("create holidays, all new")(
      blacklistDao
        .get(List(b => b.date <= holidays.last.sqlDate))
        .flatMap(old => Future.traverse(old)(b => blacklistDao.invalidate(b.id)))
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

    /** Only `operation` is timed. */
    def apply[A](name: String)(prepare: => Future[A])(operation: A => Future[Int]): Unit =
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
