package base

import com.typesafe.config.Config
import play.api.Configuration
import play.api.Environment

object ApplicationConfig {

  /**
   * Drops the connection settings of the local application.conf instead of merging them. Evolutions run on startup and
   * must never reach a personal database.
   */
  def withDatabase(database: Config): Environment => Configuration = { environment =>
    val path = "slick.dbs.default.db"
    val base = Configuration.load(environment).underlying.withoutPath("database").withoutPath(path)
    Configuration(base.withValue(path, database.root))
  }
}
