package di

import javax.inject.Inject
import javax.inject.Provider
import javax.inject.Singleton

import scala.util.Using

import auth.KeycloakRealm
import play.api.libs.json.Json
import play.api.Environment

@Singleton
class KeycloakRealmProvider @Inject() (environment: Environment) extends Provider[KeycloakRealm] {
  lazy val get = Using.resource(environment.resourceAsStream("keycloak.json").get)(Json.parse).as[KeycloakRealm]
}
