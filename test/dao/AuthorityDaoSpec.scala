package dao

import java.time.LocalDateTime
import java.util.UUID

import dao.helper.TableFilter
import database._
import database.helper.LdapUserStatus._
import models._
import security.CurrentUser
import security.Grant
import security.LWMRole._
import slick.dbio.Effect.Write

class AuthorityDaoSpec extends AbstractDaoSpec[AuthorityTable, AuthorityDb, AuthorityLike] {

  import scala.concurrent.ExecutionContext.Implicits.global

  import AbstractDaoSpec._
  import slick.jdbc.PostgresProfile.api._
  import utils.date.DateTimeOps.LocalDateTimeConverter

  private def courseManager: RoleDb =
    roles.find(_.label == CourseManager.label).get

  private def employeeRole: RoleDb =
    roles.find(_.label == EmployeeRole.label).get

  private def studentRole: RoleDb = roles.find(_.label == StudentRole.label).get

  private def adminRole: RoleDb = roles.find(_.label == Admin.label).get

  "A AuthorityDaoSpec" should {

    "create a associated basic authority for a given user" in {
      val employee =
        UserDb("id", "cid", "last", "first", "mail", EmployeeStatus, None, None)
      val lecturer =
        UserDb("id", "cid", "last", "first", "mail", LecturerStatus, None, None)
      val student =
        UserDb("id", "cid", "last", "first", "mail", StudentStatus, None, None)

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(employee, lecturer, student)),
        dao.createBasicAuthorityFor(employee).map { auth =>
          auth.user shouldBe employee.id
          auth.role shouldBe roles.find(_.label == employeeRole.label).get.id
          auth.course shouldBe None
        },
        dao.createBasicAuthorityFor(lecturer).map { auth =>
          auth.user shouldBe lecturer.id
          auth.role shouldBe roles.find(_.label == employeeRole.label).get.id
          auth.course shouldBe None
        },
        dao.createBasicAuthorityFor(student).map { auth =>
          auth.user shouldBe student.id
          auth.role shouldBe roles.find(_.label == studentRole.label).get.id
          auth.course shouldBe None
        }
      )
    }

    "not create a associated basic authority for a given user if he already has one" in {
      val student = UserDb(
        "system id",
        "cid",
        "last",
        "first",
        "mail",
        StudentStatus,
        None,
        None
      )

      runAsyncSequence(
        TableQuery[UserTable].forceInsert(student),
        dao.createBasicAuthorityFor(student),
        dao.createBasicAuthorityFor(student).failed.map { t =>
          t.getMessage.containsSlice(student.id.toString) shouldBe true
        }
      )
    }

    "delete authorities as long as the are not associated with a basic role" in {
      val student = UserDb(
        UUID.randomUUID.toString,
        "cid",
        "last",
        "first",
        "mail",
        StudentStatus,
        None,
        None
      )
      val otherUser = UserDb(
        UUID.randomUUID.toString,
        "cid",
        "last",
        "first",
        "mail",
        EmployeeStatus,
        None,
        None
      )
      val nonBasicRoles = roles.filter(r => r.label == CourseAssistant.label || r.label == CourseEmployee.label)
      val auths         = courses.take(2).zip(nonBasicRoles).map {
        case (course, role) => AuthorityDb(student.id, role.id, Some(course.id))
      }

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(otherUser, student)),
        dao.createBasicAuthorityFor(student),
        dao.tableQuery.forceInsertAll(auths)
      )

      async(dao.deleteFromCourse(auths.last.course.get, auths.head.id).failed)(_ => ())
      auths.foreach(a => async(dao.deleteFromCourse(a.course.get, a.id))(_ shouldBe a))

      async(dao.get(List(TableFilter.userFilter(student.id)), atomic = false)) { as =>
        as.map(_.asInstanceOf[Authority]).forall { a =>
          !auths.map(_.id).contains(a.id) &&
          a.role == roles.find(_.label == studentRole.label).get.id
        } shouldBe true
      }
    }

    "never delete an authority which is associated with a basic role" in {
      val student = UserDb(
        UUID.randomUUID.toString,
        "cid",
        "last",
        "first",
        "mail",
        StudentStatus,
        None,
        None
      )
      val otherUser = UserDb(
        UUID.randomUUID.toString,
        "cid",
        "last",
        "first",
        "mail",
        EmployeeStatus,
        None,
        None
      )
      val basicAuth =
        AuthorityDb(student.id, roles.find(_.label == studentRole.label).get.id)
      val course       = courses.head.id
      val nonBasicAuth = AuthorityDb(
        student.id,
        roles.find(_.label == CourseAssistant.label).get.id,
        Some(course)
      )

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(otherUser, student)),
        dao.tableQuery.forceInsertAll(List(basicAuth, nonBasicAuth))
      )

      async(dao.deleteFromCourse(course, nonBasicAuth.id))(
        _.role shouldBe nonBasicAuth.role
      )
      async(dao.deleteFromCourse(course, basicAuth.id).failed)(
        _.getMessage.containsSlice(studentRole.label) shouldBe true
      )
      async(dao.get(List(TableFilter.userFilter(student.id)), atomic = false))(
        _.size == 1
      )
    }

    "create course manager authority for a given course" in {
      val lecturer = UserDb(
        UUID.randomUUID.toString,
        "cid",
        "last",
        "first",
        "mail",
        LecturerStatus,
        None,
        None
      )
      val course1 = CourseDb("course1", "course1", "course1", lecturer.id, 1)
      val course2 = CourseDb("course2", "course2", "course2", lecturer.id, 3)

      runAsyncSequence(
        TableQuery[UserTable].forceInsert(lecturer),
        TableQuery[CourseTable].forceInsertAll(List(course1, course2)),
        dao.createAssociatedAuthorities(course1).map { auth =>
          auth.role shouldBe courseManager.id
          auth.course shouldBe Some(course1.id)
        },
        dao.createAssociatedAuthorities(course2).map { auth =>
          auth.role shouldBe courseManager.id
          auth.course shouldBe Some(course2.id)
        }
      )
    }

    "delete course manager authority for a given course" in {
      val lecturer = UserDb(
        UUID.randomUUID.toString,
        "cid",
        "last",
        "first",
        "mail",
        LecturerStatus,
        None,
        None
      )
      val course1 = CourseDb("course1", "course1", "course1", lecturer.id, 1)
      val course2 = CourseDb("course2", "course2", "course2", lecturer.id, 3)
      val auths   = List(
        AuthorityDb(lecturer.id, employeeRole.id),
        AuthorityDb(lecturer.id, courseManager.id, Some(course1.id)),
        AuthorityDb(lecturer.id, courseManager.id, Some(course2.id))
      )

      runAsyncSequence(
        TableQuery[UserTable].forceInsert(lecturer),
        TableQuery[CourseTable].forceInsertAll(List(course1, course2)),
        dao.createManyQuery(auths),
        dao.deleteCourseManagerQuery(course1).map(_ shouldBe 1),
        dao.deleteCourseManagerQuery(course2).map(_ shouldBe 1),
        dao.deleteCourseManagerQuery(course1).map(_ shouldBe 0)
      )
    }

    "delete associated authorities for a given course" in {
      val lecturer = UserDb(
        UUID.randomUUID.toString,
        "cid",
        "last",
        "first",
        "mail",
        LecturerStatus,
        None,
        None
      )
      val course1 = CourseDb("course1", "course1", "course1", lecturer.id, 1)
      val course2 = CourseDb("course2", "course2", "course2", lecturer.id, 3)
      val auths   = List(
        AuthorityDb(lecturer.id, employeeRole.id),
        AuthorityDb(lecturer.id, courseManager.id, Some(course1.id)),
        AuthorityDb(lecturer.id, courseManager.id, Some(course2.id))
      )

      runAsyncSequence(
        TableQuery[UserTable].forceInsert(lecturer),
        TableQuery[CourseTable].forceInsertAll(List(course1, course2)),
        dao.createManyQuery(auths),
        dao.deleteAssociatedAuthorities(course1).map(_ shouldBe 1),
        dao.deleteAssociatedAuthorities(course2).map(_ shouldBe 1),
        dao
          .filterBy(List(TableFilter.userFilter(lecturer.id)))
          .result
          .map(_ shouldBe auths.take(1))
      )
    }

    "update course manager authority for a given course" in {
      val oldLecturer = UserDb(
        UUID.randomUUID.toString,
        "cid",
        "last",
        "first",
        "mail",
        LecturerStatus,
        None,
        None
      )
      val newLecturer = UserDb(
        UUID.randomUUID.toString,
        "cid",
        "last",
        "first",
        "mail",
        LecturerStatus,
        None,
        None
      )
      val oldCourse1 =
        CourseDb("course1", "course1", "course1", oldLecturer.id, 1)
      val oldCourse2 =
        CourseDb("course2", "course2", "course2", oldLecturer.id, 3)
      val newCourse =
        oldCourse1.copy(lecturer = newLecturer.id, label = "new course")
      val oldLecturerAuths = List(
        AuthorityDb(oldLecturer.id, employeeRole.id),
        AuthorityDb(oldLecturer.id, courseManager.id, Some(oldCourse1.id)),
        AuthorityDb(oldLecturer.id, courseManager.id, Some(oldCourse2.id))
      )
      val newLecturerAuths = List(
        AuthorityDb(newLecturer.id, employeeRole.id)
      )

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(oldLecturer, newLecturer)),
        TableQuery[CourseTable].forceInsertAll(List(oldCourse1, oldCourse2)),
        dao.createManyQuery(oldLecturerAuths ++ newLecturerAuths),
        dao.updateAssociatedAuthorities(oldCourse1, newCourse).map {
          case (deletedRows, auth) =>
            deletedRows shouldBe 1

            auth.role shouldBe courseManager.id
            auth.course shouldBe Some(newCourse.id)
        }
      )
    }

    "successfully return all authorities for a user's system id" in {
      val lecturer1 = UserDb(
        UUID.randomUUID.toString,
        "cid",
        "last",
        "first",
        "mail",
        LecturerStatus,
        None,
        None
      )
      val lecturer2 = UserDb(
        UUID.randomUUID.toString,
        "cid",
        "last",
        "first",
        "mail",
        LecturerStatus,
        None,
        None
      )
      val lecturer3 = UserDb(
        UUID.randomUUID.toString,
        "cid",
        "last",
        "first",
        "mail",
        LecturerStatus,
        None,
        None
      )
      val auths = List(
        AuthorityDb(lecturer1.id, employeeRole.id),
        AuthorityDb(lecturer1.id, adminRole.id),
        AuthorityDb(lecturer2.id, employeeRole.id),
        AuthorityDb(lecturer3.id, employeeRole.id)
      )

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(
          List(lecturer1, lecturer2, lecturer3)
        ),
        dao.createManyQuery(auths)
      )

      async(dao.currentUser(lecturer1.systemId.toUpperCase)) { user =>
        user.value.id shouldBe lecturer1.id
        user.value.grants should contain theSameElementsAs List(
          Grant(EmployeeRole.label, None),
          Grant(Admin.label, None)
        )
      }
      async(dao.currentUser(lecturer2.systemId))(
        _ shouldBe Some(CurrentUser(lecturer2.id, Seq(Grant(EmployeeRole.label, None))))
      )
    }

    "take user and roles from one record if a system id occurs twice" in {
      val first  = UserDb("twice" + UUID.randomUUID, "", "", "", "", EmployeeStatus, None, None, id = new UUID(0, 1))
      val second = first.copy(id = new UUID(0, 2))

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(second, first)),
        dao.createManyQuery(List(AuthorityDb(second.id, adminRole.id), AuthorityDb(first.id, employeeRole.id)))
      )

      async(dao.currentUser(first.systemId))(
        _ shouldBe Some(CurrentUser(first.id, Seq(Grant(EmployeeRole.label, None))))
      )
      async(app.injector.instanceOf(classOf[UserDao]).getBySystemId(first.systemId, atomic = false))(
        _.map(_.id) shouldBe Some(first.id)
      )
    }

    "prefer the exact system id over one in a different case" in {
      val lower = UserDb("same" + UUID.randomUUID, "", "", "", "", EmployeeStatus, None, None)
      val upper = lower.copy(systemId = lower.systemId.toUpperCase, id = UUID.randomUUID)

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(lower, upper)),
        dao.createManyQuery(List(AuthorityDb(lower.id, employeeRole.id), AuthorityDb(upper.id, adminRole.id)))
      )

      async(dao.currentUser(lower.systemId))(
        _ shouldBe Some(CurrentUser(lower.id, Seq(Grant(EmployeeRole.label, None))))
      )
      async(dao.currentUser(upper.systemId))(
        _ shouldBe Some(CurrentUser(upper.id, Seq(Grant(Admin.label, None))))
      )
    }

    "know no current user without valid authorities" in {
      val user      = UserDb(UUID.randomUUID.toString, "", "", "", "", EmployeeStatus, None, None)
      val authority = AuthorityDb(user.id, employeeRole.id)

      runAsyncSequence(
        TableQuery[UserTable].forceInsert(user),
        dao.createQuery(authority),
        dao.invalidateSingle(authority.id)
      )

      async(dao.currentUser(user.systemId))(_ shouldBe None)
      async(dao.currentUser("unknown"))(_ shouldBe None)
    }
  }

  protected override val dbEntity: AuthorityDb = authorities.head

  protected override val invalidDuplicateOfDbEntity: AuthorityDb =
    dbEntity.copy(id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: AuthorityDb =
    dbEntity.copy(role = UUID.randomUUID)

  protected override val validUpdateOnDbEntity: AuthorityDb =
    dbEntity.copy(lastModified = LocalDateTime.now.plusDays(1).timestamp)

  protected override val dbEntities: List[AuthorityDb] = authorities.tail

  protected override val dependencies: DBIOAction[Unit, NoStream, Write] =
    DBIO.seq(
      TableQuery[UserTable].forceInsertAll(employees),
      TableQuery[RoleTable].forceInsertAll(roles),
      TableQuery[CourseTable].forceInsertAll(courses)
    )

  protected override val lwmAtom: AuthorityAtom = {
    val course = for {
      courseId <- dbEntity.course
      courseDb <- courses.find(_.id == courseId)
      employee <- employees.find(_.id == courseDb.lecturer)
    } yield CourseAtom(
      courseDb.label,
      courseDb.description,
      courseDb.abbreviation,
      employee.toUniqueEntity,
      courseDb.semesterIndex,
      courseDb.id
    )

    AuthorityAtom(
      employees.find(_.id == dbEntity.user).get.toUniqueEntity,
      roles.find(_.id == dbEntity.role).get.toUniqueEntity,
      course,
      dbEntity.id
    )
  }

  protected override def name: String = "authority"

  protected override val dao: AuthorityDao =
    app.injector.instanceOf(classOf[AuthorityDao])
}
