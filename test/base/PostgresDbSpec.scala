package base

import database.helper.DatabaseTables
import slick.jdbc.JdbcProfile

abstract class PostgresDbSpec extends DatabaseSpec with DatabaseTables {
  implicit override val profile: JdbcProfile = _root_.slick.jdbc.PostgresProfile

  import profile.api._

  protected def dependencies: DBIOAction[Unit, NoStream, Effect.Write]

  protected override def beforeAll(): Unit = {
    super.beforeAll()

    createSchemas()
  }

  protected override def afterAll(): Unit = {
    super.afterAll()

    dropSchemas()
    db.close()
  }

  protected def createSchemas(): Unit = runAsyncSequence(createAction(), dependencies)

  protected def dropSchemas(): Unit = runAsyncSequence(dropAction())

  protected def clearTables(): Unit = runAsyncSequence(tables.reverse.map(_.delete)*)
}
