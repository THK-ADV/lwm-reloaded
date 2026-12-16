package di

import javax.inject.Inject
import javax.inject.Provider
import javax.inject.Singleton

import play.api.db.slick.DatabaseConfigProvider
import slick.jdbc.PostgresProfile
import slick.jdbc.PostgresProfile.api._

@Singleton
class DatabaseProvider @Inject() (config: DatabaseConfigProvider) extends Provider[Database] {
  // The same backend object at runtime. Its type depends on the path through the config.
  lazy val get = config.get[PostgresProfile].db.asInstanceOf[Database]
}
