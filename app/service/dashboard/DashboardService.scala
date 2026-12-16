package service.dashboard

import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.DashboardDao
import dao.SemesterDao
import dao.UserDao
import models._
import utils.Ops.unwrap

trait DashboardService {
  def dashboard(systemId: String, config: DashboardConfig): Future[Dashboard]
}

final class DashboardServiceImpl @Inject() (
    dao: DashboardDao,
    semesterDao: SemesterDao,
    userDao: UserDao,
    private implicit val ctx: ExecutionContext
) extends DashboardService {

  override def dashboard(systemId: String, config: DashboardConfig): Future[Dashboard] =
    for {
      semester <- currentSemester()
      user     <- currentUser(systemId, config.atomic)
      board    <- user match {
        case _: Employee | _: Lecturer => dao.employeeDashboard(user, semester, config)
        case student: StudentLike      => dao.studentDashboard(student, semester, config)
        case _                         =>
          Future.failed(new Throwable(s"unknown user type $user"))
      }
    } yield board

  private def currentUser(systemId: String, atomic: Boolean) =
    unwrap(userDao.getBySystemId(systemId, atomic), () => s"none or more than one user found for systemId $systemId")

  private def currentSemester(): Future[Semester] =
    unwrap(
      semesterDao.current,
      () => "none or more than one semester was found, but there should only one current semester"
    )
}
