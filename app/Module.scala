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

  private def bindServices(): Unit = {
    bind(classOf[Webservice]).in(classOf[Singleton])
    bind(classOf[BlacklistApiService])
      .to(classOf[BlacklistApiServiceImpl])
      .in(classOf[Singleton])
    bind(classOf[OAuthAuthorization])
      .to(classOf[KeycloakAuthorization])
      .in(classOf[Singleton])
    bind(classOf[BackupService])
      .to(classOf[PSQLBackupService])
      .in(classOf[Singleton])

    bind(classOf[ScheduleService]).toProvider(classOf[ScheduleServiceProvider])
    bind(classOf[KeycloakRealm]).toProvider(classOf[KeycloakRealmProvider])
    bind(classOf[MailerService]).toProvider(classOf[MailerServiceProvider])
    bind(classOf[KeycloakApiConfig]).toProvider(
      classOf[KeycloakApiConfigProvider]
    )

    bind(classOf[SecurityActionChain])
      .to(classOf[SecurityActionChainImpl])
      .in(classOf[Singleton])
  }

  private def bindDaos(): Unit = {
    bind(classOf[SemesterDao])
      .to(classOf[SemesterDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[AuthorityDao])
      .to(classOf[AuthorityDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[RoleDao]).to(classOf[RoleDaoImpl]).in(classOf[Singleton])
    bind(classOf[AssignmentEntryDao])
      .to(classOf[AssignmentEntryDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[BlacklistDao])
      .to(classOf[BlacklistDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[CourseDao]).to(classOf[CourseDaoImpl]).in(classOf[Singleton])
    bind(classOf[DegreeDao]).to(classOf[DegreeDaoImpl]).in(classOf[Singleton])
    bind(classOf[GroupDao]).to(classOf[GroupDaoImpl]).in(classOf[Singleton])
    bind(classOf[RoomDao]).to(classOf[RoomDaoImpl]).in(classOf[Singleton])
    bind(classOf[LabworkApplicationDao])
      .to(classOf[LabworkApplicationDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[LabworkDao]).to(classOf[LabworkDaoImpl]).in(classOf[Singleton])
    bind(classOf[ReportCardEntryDao])
      .to(classOf[ReportCardEntryDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[ReportCardEntryTypeDao])
      .to(classOf[ReportCardEntryTypeDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[ReportCardEvaluationDao])
      .to(classOf[ReportCardEvaluationDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[ReportCardEvaluationPatternDao])
      .to(classOf[ReportCardEvaluationPatternDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[ReportCardRescheduledDao])
      .to(classOf[ReportCardRescheduledDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[RoleDao]).to(classOf[RoleDaoImpl]).in(classOf[Singleton])
    bind(classOf[ScheduleEntryDao])
      .to(classOf[ScheduleEntryDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[TimetableDao])
      .to(classOf[TimetableDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[UserDao]).to(classOf[UserDaoImpl]).in(classOf[Singleton])
    bind(classOf[DashboardDao])
      .to(classOf[DashboardDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[LwmServiceDao])
      .to(classOf[LwmServiceDaoImpl])
      .in(classOf[Singleton])
    bind(classOf[AnnotationDao])
      .to(classOf[AnnotationDaoImpl])
      .in(classOf[Singleton])

    bind(classOf[AssignmentEntryService])
      .to(classOf[AssignmentEntryServiceImpl])
      .in(classOf[Singleton])
    bind(classOf[ReportCardEntryService])
      .to(classOf[ReportCardEntryServiceImpl])
      .in(classOf[Singleton])
    bind(classOf[DashboardService])
      .to(classOf[DashboardServiceImpl])
      .in(classOf[Singleton])
    bind(classOf[StudentSearchService])
      .to(classOf[StudentSearchServiceImpl])
      .in(classOf[Singleton])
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
