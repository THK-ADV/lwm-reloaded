package base

import java.util.UUID

import scala.util.Using

import io.zonky.test.db.postgres.embedded.EmbeddedPostgres
import play.api.Configuration
import slick.jdbc.PostgresProfile.api.Database

private object TestPostgres {
  // One server per forked test JVM. The library stops it and removes its data on JVM exit.
  private val server = EmbeddedPostgres
    .builder()
    .setServerConfig("listen_addresses", "localhost")
    .setServerConfig("unix_socket_directories", "")
    .setServerConfig("fsync", "on")
    .setServerConfig("synchronous_commit", "on")
    .start()

  def freshDatabase(): Database = {
    val name = "test_" + UUID.randomUUID().toString.replace("-", "")
    Using.resource(server.getPostgresDatabase.getConnection) { connection =>
      Using.resource(connection.createStatement())(_.execute(s"CREATE DATABASE $name"))
    }
    val config = Configuration(
      "database.url"            -> server.getJdbcUrl("postgres", name),
      "database.connectionPool" -> "HikariCP"
    )
    Database.forConfig("database", config.underlying)
  }
}
