package base

import scala.concurrent.duration._
import scala.concurrent.Future
import scala.util.Using

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.Assertion
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import slick.jdbc.PostgresProfile.api.Database

abstract class PostgresDbSpec
    extends AnyWordSpec
    with TestBaseDefinition
    with GuiceOneAppPerSuite
    with LwmFakeApplication {
  val profile = slick.jdbc.PostgresProfile
  val db      = app.injector.instanceOf(classOf[Database])

  import profile.api._

  protected def dependencies: DBIOAction[Unit, NoStream, Effect.Write] = DBIO.successful(())

  protected final def runAsync[R](action: DBIOAction[R, NoStream, Nothing])(assert: R => Assertion | Unit): Unit =
    async(db.run(action))(assert)

  protected final def runAsyncSequence[R](args: DBIO[R]*): Unit =
    async(db.run(DBIO.seq(args*).transactionally))(_ => ())

  protected override def beforeAll(): Unit = {
    super.beforeAll()

    runAsyncSequence(dependencies)
  }

  /** Exercise fail-closed lookup on the pre-consolidation schema of this disposable test database. */
  protected def withLegacyCampusIds[A](test: => A): A = {
    runAsyncSequence(sqlu"""drop index "USERS_CAMPUS_ID_unique"""")
    try test
    finally runAsyncSequence(sqlu"""create unique index "USERS_CAMPUS_ID_unique" on "USERS" (lower("CAMPUS_ID"))""")
  }

  /** Commit the first transaction only once PostgreSQL confirms it is blocking the second one. */
  protected def afterLock[A](first: DBIO[?])(second: => Future[A]): Future[A] = {
    val blocked = SimpleDBIO { ctx =>
      val pending  = second
      val deadline = 4.seconds.fromNow
      Using.resource(ctx.connection.createStatement()) { statement =>
        def waiting =
          Using.resource(
            statement.executeQuery(
              "select from pg_locks where not granted and pg_backend_pid() = any(pg_blocking_pids(pid))"
            )
          )(_.next())
        while (!waiting) {
          if (pending.isCompleted || deadline.isOverdue()) fail("second transaction did not wait for the first")
        }
      }
      pending
    }
    db.run(first.andThen(blocked).transactionally).flatten
  }
}
