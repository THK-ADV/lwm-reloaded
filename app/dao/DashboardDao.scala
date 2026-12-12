package dao

import java.time.LocalDate
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.TableFilter.sinceFilter
import dao.helper.TableFilter.userFilter
import database.helper.LdapUserStatus.EmployeeStatus
import database.helper.LdapUserStatus.StudentStatus
import models._
import service.dashboard.DashboardConfig
import service.dashboard.DashboardEvaluationResult
import service.dashboard.DashboardGroupLabel
import slick.jdbc.PostgresProfile.api._

trait DashboardDao {
  def studentDashboard(student: StudentLike, semester: Semester, config: DashboardConfig): Future[StudentDashboard]

  def employeeDashboard(employee: User, semester: Semester, config: DashboardConfig): Future[EmployeeDashboard]
}

final class DashboardDaoImpl @Inject() (
    db: Database,
    labworkDao: LabworkDao,
    labworkApplicationDao: LabworkApplicationDao,
    reportCardEntryDao: ReportCardEntryDao,
    reportCardEvaluationDao: ReportCardEvaluationDao,
    groupDao: GroupDao,
    authorityDao: AuthorityDao,
    scheduleEntryDao: ScheduleEntryDao,
    private implicit val executionContext: ExecutionContext
) extends DashboardDao {

  import utils.date.DateTimeOps._

  override def studentDashboard(
      student: StudentLike,
      semester: Semester,
      config: DashboardConfig
  ): Future[StudentDashboard] =
    for {
      labworks     <- labworksToApplyFor(semester.id, student.enrollmentId, config.atomic)
      applications <- labworkApplicationsFor(semester.id, student.id, config.atomic)
      cards        <- reportCardsSinceNow(semester.id, student.id, config)
      results      <- reportCardEvaluationFor(student.id)
      groups       <- groupsFor(student.id, semester.id)
      courses      <- restrictedCourses(student.id)
      entries      <- scheduleEntries(student.id, semester, courses, config)
    } yield StudentDashboard(
      student,
      StudentStatus,
      semester,
      labworks,
      applications,
      groups,
      config.select(cards)(_._1.labworkId, e => (e._1.date, e._1.start)),
      results,
      entries
    )

  override def employeeDashboard(
      employee: User,
      semester: Semester,
      config: DashboardConfig
  ): Future[EmployeeDashboard] =
    for {
      courses <- restrictedCourses(employee.id)
      entries <- scheduleEntries(employee.id, semester, courses, config)
    } yield EmployeeDashboard(employee, EmployeeStatus, semester, courses, entries)

  private def groupsFor(
      student: UUID,
      semester: UUID
  ): Future[Seq[DashboardGroupLabel]] = {
    val query = for {
      g <- groupDao.filterValidOnly(g => g.inSemester(semester) && g.contains(student))
      l <- g.labworkFk
    } yield (g.label, l.label, l.id)

    db.run(query.result.map(_.map(t => DashboardGroupLabel(t._1, t._2, t._3))))
  }

  private def labworksToApplyFor(
      semester: UUID,
      degree: UUID,
      atomic: Boolean
  ): Future[Seq[LabworkLike]] =
    labworkDao.get(
      List(
        LabworkDao.semesterFilter(semester),
        LabworkDao.degreeFilter(degree)
      ),
      atomic
    )

  private def labworkApplicationsFor(
      semester: UUID,
      student: UUID,
      atomic: Boolean
  ): Future[Seq[LabworkApplicationLike]] =
    labworkApplicationDao.filter(
      app => app.inSemester(semester) && app.user === student,
      atomic
    )

  private def reportCardsSinceNow(
      semester: UUID,
      student: UUID,
      config: DashboardConfig
  ): Future[Seq[(ReportCardEntryLike, Set[ReportCardRescheduledLike])]] = {
    val cardsQuery = reportCardEntryDao.filterValidOnly(e =>
      e.user === student &&
        e.inSemester(semester) &&
        e.labworkFk.filter(_.published).exists
    )
    val query = cardsQuery.filterIf(config.entriesSinceNow)(sinceFilter(LocalDate.now.sqlDate))
    reportCardEntryDao.withReschedules(query, atomic = config.atomic)
  }

  private def reportCardEvaluationFor(student: UUID): Future[Seq[DashboardEvaluationResult]] =
    reportCardEvaluationDao.get(List(userFilter(student)), atomic = true).map { evaluations =>
      evaluations
        .groupBy(_.labworkId)
        .valuesIterator
        .map { group =>
          val labwork = group.head.asInstanceOf[ReportCardEvaluationAtom].labwork
          DashboardEvaluationResult(
            labwork.course.abbreviation,
            labwork.semester.abbreviation,
            passed = group.forall(_.bool),
            bonus = group.iterator.map(_.int).sum
          )
        }
        .toSeq
    }

  private def restrictedCourses(userId: UUID): Future[Seq[CourseAtom]] =
    authorityDao.get(List(userFilter(userId)), atomic = true).map(_.flatMap(_.asInstanceOf[AuthorityAtom].course))

  private def scheduleEntries(
      user: UUID,
      semester: Semester,
      courses: Seq[CourseAtom],
      config: DashboardConfig
  ): Future[Seq[ScheduleEntryLike]] = {
    val ids   = courses.map(_.id)
    val query = scheduleEntryDao
      .filterValidOnly(q => q.inSemester(semester.id) && q.memberOfCourses(ids))
      .filterIf(config.ownEntriesOnly)(_.containsSupervisor(user))
      .filterIf(config.entriesSinceNow)(sinceFilter(LocalDate.now.sqlDate))
    scheduleEntryDao
      .getByQuery(query, atomic = config.atomic)
      .map(entries => config.select(entries)(_.labworkId, e => (e.date, e.start)))
  }
}
