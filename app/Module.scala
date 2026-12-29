import javax.inject.Singleton

import auth.KeycloakAuthorization
import auth.KeycloakRealm
import auth.OAuthAuthorization
import com.google.inject.AbstractModule
import com.google.inject.Provides
import dao._
import keycloakapi.KeycloakApiConfig
import play.api.db.slick.DatabaseConfigProvider
import play.api.Configuration
import play.api.Environment
import security.SecurityActionChain
import security.SecurityActionChainImpl
import service._
import service.backup.BackupService
import service.backup.PSQLBackupService
import slick.jdbc.PostgresProfile
import slick.jdbc.PostgresProfile.api._

class Module extends AbstractModule {

  override def configure(): Unit = {
    bindDaos()
    bindServices()
  }

  private def bindSingleton[A](api: Class[A], implementation: Class[? <: A]): Unit =
    bind(api).to(implementation).in(classOf[Singleton])

  private def bindServices(): Unit = {
    bind(classOf[DailyTasks]).asEagerSingleton()
    bindSingleton(classOf[OAuthAuthorization], classOf[KeycloakAuthorization])
    bindSingleton(classOf[BackupService], classOf[PSQLBackupService])

    bindSingleton(classOf[SecurityActionChain], classOf[SecurityActionChainImpl])
  }

  private def bindDaos(): Unit = {
    bindSingleton(classOf[SemesterDao], classOf[SemesterDaoImpl])
    bindSingleton(classOf[AuthorityDao], classOf[AuthorityDaoImpl])
    bindSingleton(classOf[RoleDao], classOf[RoleDaoImpl])
    bindSingleton(classOf[AssignmentEntryDao], classOf[AssignmentEntryDaoImpl])
    bindSingleton(classOf[BlacklistDao], classOf[BlacklistDaoImpl])
    bindSingleton(classOf[CourseDao], classOf[CourseDaoImpl])
    bindSingleton(classOf[DegreeDao], classOf[DegreeDaoImpl])
    bindSingleton(classOf[GroupDao], classOf[GroupDaoImpl])
    bindSingleton(classOf[RoomDao], classOf[RoomDaoImpl])
    bindSingleton(classOf[LabworkApplicationDao], classOf[LabworkApplicationDaoImpl])
    bindSingleton(classOf[LabworkDao], classOf[LabworkDaoImpl])
    bindSingleton(classOf[ReportCardEntryDao], classOf[ReportCardEntryDaoImpl])
    bindSingleton(classOf[ReportCardEntryTypeDao], classOf[ReportCardEntryTypeDaoImpl])
    bindSingleton(classOf[ReportCardEvaluationDao], classOf[ReportCardEvaluationDaoImpl])
    bindSingleton(classOf[ReportCardRescheduledDao], classOf[ReportCardRescheduledDaoImpl])
    bindSingleton(classOf[ScheduleEntryDao], classOf[ScheduleEntryDaoImpl])
    bindSingleton(classOf[TimetableDao], classOf[TimetableDaoImpl])
    bindSingleton(classOf[UserDao], classOf[UserDaoImpl])
    bindSingleton(classOf[DashboardDao], classOf[DashboardDaoImpl])
    bindSingleton(classOf[StudentSearchDao], classOf[StudentSearchDaoImpl])
    bindSingleton(classOf[LwmServiceDao], classOf[LwmServiceDaoImpl])
    bindSingleton(classOf[AnnotationDao], classOf[AnnotationDaoImpl])
  }

  @Provides @Singleton
  def database(config: DatabaseConfigProvider): Database =
    // The same backend object at runtime. Its type depends on the path through the config.
    config.get[PostgresProfile].db.asInstanceOf[Database]

  @Provides @Singleton
  def keycloakRealm(environment: Environment, config: Configuration): KeycloakRealm =
    KeycloakRealm.from(environment, config)

  @Provides
  def keycloakApi(realm: KeycloakRealm, config: Configuration): KeycloakApiConfig =
    KeycloakApiConfig(
      realm,
      config.get[String]("keycloak.clientId"),
      config.getOptional[String]("keycloak.clientSecret").getOrElse("")
    )

  @Provides @Singleton
  def scheduleService(config: Configuration): ScheduleService = {
    def setting(name: String, default: Int) = config.getOptional[Int](s"lwm.schedule.$name").getOrElse(default)
    new ScheduleService(setting("populations", 20), setting("generations", 100), setting("elites", 10))
  }
}
