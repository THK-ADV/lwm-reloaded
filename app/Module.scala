import javax.inject.Singleton

import org.apache.pekko.actor.ActorRef
import auth.KeycloakAuthorization
import auth.KeycloakRealm
import auth.OAuthAuthorization
import com.google.inject.name.Names
import com.google.inject.AbstractModule
import dao._
import di._
import keycloakapi.KeycloakApiConfig
import play.api.Configuration
import play.api.Environment
import security.SecurityActionChain
import security.SecurityActionChainImpl
import service._
import service.actor.ActorScheduler
import service.actor.BackupServiceActor
import service.actor.BlacklistApiServiceActor
import service.actor.SemesterCreationActor
import service.backup.BackupService
import service.backup.PSQLBackupService
import service.dashboard.DashboardService
import service.dashboard.DashboardServiceImpl
import slick.jdbc.JdbcProfile
import slick.jdbc.PostgresProfile.api._

class Module(environment: Environment, implicit val config: Configuration) extends AbstractModule with ConfigReader {

  override def configure(): Unit = {
    super.configure()

    bindDatabase()
    bindDaos()
    bindServices()
    bindActors()
  }

  private def bindSingleton[A](api: Class[A], implementation: Class[? <: A]): Unit =
    bind(api).to(implementation).in(classOf[Singleton])

  private def bindServices(): Unit = {
    bind(classOf[Webservice]).in(classOf[Singleton])
    bindSingleton(classOf[BlacklistApiService], classOf[BlacklistApiServiceImpl])
    bindSingleton(classOf[OAuthAuthorization], classOf[KeycloakAuthorization])
    bindSingleton(classOf[BackupService], classOf[PSQLBackupService])

    bind(classOf[ScheduleService]).toProvider(classOf[ScheduleServiceProvider])
    bind(classOf[KeycloakRealm]).toProvider(classOf[KeycloakRealmProvider])
    bind(classOf[MailerService]).toProvider(classOf[MailerServiceProvider])
    bind(classOf[KeycloakApiConfig]).toProvider(classOf[KeycloakApiConfigProvider])

    bindSingleton(classOf[AssignmentEntryService], classOf[AssignmentEntryServiceImpl])
    bindSingleton(classOf[ReportCardEntryService], classOf[ReportCardEntryServiceImpl])
    bindSingleton(classOf[DashboardService], classOf[DashboardServiceImpl])
    bindSingleton(classOf[StudentSearchService], classOf[StudentSearchServiceImpl])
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
    bindSingleton(classOf[ReportCardEvaluationPatternDao], classOf[ReportCardEvaluationPatternDaoImpl])
    bindSingleton(classOf[ReportCardRescheduledDao], classOf[ReportCardRescheduledDaoImpl])
    bindSingleton(classOf[ScheduleEntryDao], classOf[ScheduleEntryDaoImpl])
    bindSingleton(classOf[TimetableDao], classOf[TimetableDaoImpl])
    bindSingleton(classOf[UserDao], classOf[UserDaoImpl])
    bindSingleton(classOf[DashboardDao], classOf[DashboardDaoImpl])
    bindSingleton(classOf[LwmServiceDao], classOf[LwmServiceDaoImpl])
    bindSingleton(classOf[AnnotationDao], classOf[AnnotationDaoImpl])
  }

  private def bindActors(): Unit = {
    bind(classOf[ActorScheduler]).asEagerSingleton()

    bind(classOf[ActorRef])
      .annotatedWith(classOf[BackupServiceActorAnnotation])
      .toProvider(classOf[BackupServiceActorProvider])
    bind(classOf[Any])
      .annotatedWith(Names.named("backupMessage"))
      .toInstance(BackupServiceActor.BackupRequestAsync)
    bindConstant()
      .annotatedWith(Names.named("backupFireTime"))
      .to(config("lwm.backup.localTime").getOrElse(""))

    bind(classOf[ActorRef])
      .annotatedWith(classOf[SemesterCreationActorAnnotation])
      .toProvider(classOf[SemesterCreationActorProvider])
    bind(classOf[Any])
      .annotatedWith(Names.named("semesterCreationMessage"))
      .toInstance(SemesterCreationActor.CreationRequestAsync)
    bindConstant()
      .annotatedWith(Names.named("semesterCreationFireTime"))
      .to(config("lwm.semester.localTime").getOrElse(""))

    bind(classOf[ActorRef])
      .annotatedWith(classOf[BlacklistApiServiceActorAnnotation])
      .toProvider(classOf[BlacklistApiServiceActorProvider])
    bind(classOf[Any])
      .annotatedWith(Names.named("blacklistDownloadMessage"))
      .toInstance(BlacklistApiServiceActor.BlacklistDownloadRequestSync)
    bindConstant()
      .annotatedWith(Names.named("blacklistDownloadFireTime"))
      .to(config("lwm.blacklist.localTime").getOrElse(""))
  }

  private def bindDatabase(): Unit = {
    bind(classOf[Database]).toProvider(classOf[DatabaseProvider])
    bind(classOf[JdbcProfile]).toProvider(classOf[JdbcProfileProvider])
    bind(classOf[DatabaseCloseHook]).asEagerSingleton()
  }
}
