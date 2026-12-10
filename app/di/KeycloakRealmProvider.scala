package di

import auth.KeycloakRealm
import play.api.Environment
import play.api.libs.json.Json

import javax.inject.{Inject, Provider, Singleton}
import scala.util.Using

@Singleton
class KeycloakRealmProvider @Inject() (environment: Environment) extends Provider[KeycloakRealm] {
  lazy val get = Using.resource(environment.resourceAsStream("keycloak.json").get)(Json.parse).as[KeycloakRealm]
}
