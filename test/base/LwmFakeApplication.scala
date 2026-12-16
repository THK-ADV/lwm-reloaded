package base

import auth.KeycloakRealm
import org.apache.pekko.stream.Materializer
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.inject.guice.GuiceableModule
import play.api.Configuration

trait LwmFakeApplication {
  self: GuiceOneAppPerSuite =>

  private val port         = sys.env.getOrElse("LWM_TEST_DB_PORT", "5432")
  private val fakeDbConfig = Configuration(
    "database.properties.url"          -> s"jdbc:postgresql://localhost:$port/postgres",
    "database.properties.user"         -> "postgres",
    "database.properties.databaseName" -> "postgres",
    "database.properties.password"     -> ""
  )

  implicit lazy val materializer: Materializer = app.materializer

  protected def bindings: Seq[GuiceableModule] = Seq.empty

  override def fakeApplication() =
    new GuiceApplicationBuilder()
      .configure(fakeDbConfig)
      .overrides(bind(classOf[KeycloakRealm]).toInstance(KeycloakRealm("https://auth.example.org", "test")))
      .overrides(bindings*)
      .build()
}
