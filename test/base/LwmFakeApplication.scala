package base

import auth.KeycloakRealm
import org.apache.pekko.stream.Materializer
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.inject.guice.GuiceableModule
import slick.jdbc.PostgresProfile.api.Database

trait LwmFakeApplication {
  self: GuiceOneAppPerSuite =>

  implicit lazy val materializer: Materializer = app.materializer

  protected def bindings: Seq[GuiceableModule] = Seq.empty

  override def fakeApplication() =
    new GuiceApplicationBuilder()
      .configure(
        "lwm.backup.path"                    -> "",
        "lwm.backup.localTime"               -> "",
        "lwm.blacklist.localTime"            -> "",
        "lwm.semester.localTime"             -> "",
        "keycloak.api.baseUrl"               -> "https://auth.example.invalid",
        "keycloak.api.realm"                 -> "test",
        "keycloak.api.admin-cli.clientId"    -> "test",
        "keycloak.api.admin-cli.clintSecret" -> ""
      )
      .overrides(
        bind(classOf[Database]).toInstance(TestPostgres.freshDatabase()),
        bind(classOf[KeycloakRealm]).toInstance(KeycloakRealm("https://auth.example.invalid", "test"))
      )
      .overrides(bindings*)
      .build()
}
