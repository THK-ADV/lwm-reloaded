package base

import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import slick.jdbc.JdbcProfile
import slick.jdbc.PostgresProfile.api.Database

trait DatabaseSpec
    extends AnyWordSpec
    with TestBaseDefinition
    with GuiceOneAppPerSuite
    with LwmFakeApplication
    with AsyncSpec {
  val db = app.injector.instanceOf(classOf[Database])

  implicit val profile: JdbcProfile

  import profile.api._

  protected final def runAsync[R](action: DBIOAction[R, NoStream, Nothing])(assert: R => Unit): Unit =
    async(db.run(action))(assert)

  protected final def runAsyncSequence[R](args: DBIO[R]*): Unit =
    async(db.run(DBIO.seq(args*).transactionally))(_ => ())
}
