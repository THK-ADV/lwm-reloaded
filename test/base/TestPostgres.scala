package base

import java.util.UUID

import scala.util.Using

import com.typesafe.config.Config
import com.typesafe.config.ConfigFactory
import io.zonky.test.db.postgres.embedded.EmbeddedPostgres

private object TestPostgres {
  // One server per forked test JVM. The library stops it and removes its data on JVM exit.
  private val server = EmbeddedPostgres
    .builder()
    .setServerConfig("listen_addresses", "localhost")
    .setServerConfig("unix_socket_directories", "")
    .setServerConfig("fsync", "on")
    .setServerConfig("synchronous_commit", "on")
    .start()

  /** Connection settings of a new, empty database. The application creates its schema through evolutions. */
  def freshDatabase(): Config = {
    val name = "test_" + UUID.randomUUID().toString.replace("-", "")
    Using.resource(server.getPostgresDatabase.getConnection) { connection =>
      Using.resource(connection.createStatement())(_.execute(s"CREATE DATABASE $name"))
    }
    ConfigFactory.parseString(s"""url = "${server.getJdbcUrl("postgres", name)}"""")
  }
}
