package base

import org.apache.pekko.stream.Materializer
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.inject.guice.GuiceableModule

trait LwmFakeApplication {
  self: GuiceOneAppPerSuite =>

  implicit lazy val materializer: Materializer = app.materializer

  protected def bindings: Seq[GuiceableModule] = Seq.empty

  override def fakeApplication() =
    new GuiceApplicationBuilder()
      .loadConfig(ApplicationConfig.withDatabase(TestPostgres.freshDatabase()))
      .configure(
        "lwm.backup.path"         -> "",
        "lwm.backup.localTime"    -> "",
        "lwm.blacklist.localTime" -> "",
        "lwm.semester.localTime"  -> "",
        "keycloak.authUrl"        -> "https://auth.example.invalid/auth",
        "keycloak.realm"          -> "test",
        "keycloak.clientId"       -> "lwm-backend",
        "keycloak.clientSecret"   -> ""
      )
      .overrides(bindings*)
      .build()
}
