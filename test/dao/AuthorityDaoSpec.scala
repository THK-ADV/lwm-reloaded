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

class AuthorityDaoSpec extends AbstractDaoSpec[AuthorityTable, AuthorityDb, Authority] {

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
        _ shouldBe Some(CurrentUser(lecturer2.id, Seq(Grant(EmployeeRole.label, None)), isStaff = true))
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
        _ shouldBe Some(CurrentUser(first.id, Seq(Grant(EmployeeRole.label, None)), isStaff = true))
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
        _ shouldBe Some(CurrentUser(lower.id, Seq(Grant(EmployeeRole.label, None)), isStaff = true))
      )
      async(dao.currentUser(upper.systemId))(
        _ shouldBe Some(CurrentUser(upper.id, Seq(Grant(Admin.label, None)), isStaff = true))
      )
    }

    "prefer the account with a role if several share a system id" in {
      val first  = UserDb("twice" + UUID.randomUUID, "", "", "", "", EmployeeStatus, None, None, id = new UUID(0, 3))
      val second = first.copy(id = new UUID(0, 4))

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(first, second)),
        dao.tableQuery.forceInsert(AuthorityDb(second.id, employeeRole.id))
      )

      async(dao.currentUser(first.systemId))(_.map(_.id) shouldBe Some(second.id))
    }

    "prefer an active account over an inactive exact match and exclude inactive roles" in {
      val active   = employees.head.copy(systemId = "active", id = UUID.randomUUID)
      val inactive = active.copy(systemId = "ACTIVE", id = UUID.randomUUID, invalidated = Some(active.lastModified))
      val retired  = courseManager.copy(id = UUID.randomUUID, invalidated = Some(active.lastModified))
      val course   = courses.head.id
      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(active, inactive)),
        TableQuery[RoleTable].forceInsert(retired),
        dao.tableQuery.forceInsertAll(
          List(
            AuthorityDb(inactive.id, adminRole.id),
            AuthorityDb(active.id, employeeRole.id),
            AuthorityDb(active.id, retired.id, Some(course))
          )
        )
      )

      async(dao.currentUser(inactive.systemId))(
        _ shouldBe Some(CurrentUser(active.id, Seq(Grant(EmployeeRole.label, None)), isStaff = true))
      )
      async(dao.ofCourse(course))(_.value shouldBe "[]")
      async(dao.ofUser(active.id))(_.value should not include courseManager.label)
      runAsyncSequence(
        TableQuery[UserTable].filter(_.id === active.id).map(_.invalidated).update(Some(active.lastModified))
      )
      async(dao.currentUser(active.systemId).failed)(_ shouldBe AuthorityDao.InvalidatedUser)
    }

    "keep the selected account even if only its duplicate has a correctly scoped grant" in {
      val first  = UserDb("legacy" + UUID.randomUUID, "", "", "", "", StudentStatus, None, None)
      val second = first.copy(systemId = first.systemId.toUpperCase, id = UUID.randomUUID)
      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(first, second)),
        dao.tableQuery.forceInsertAll(
          List(AuthorityDb(first.id, studentRole.id, Some(courses.head.id)), AuthorityDb(second.id, adminRole.id))
        )
      )

      async(dao.currentUser(first.systemId))(_ shouldBe Some(CurrentUser(first.id, Seq.empty, isStaff = false)))
      async(dao.currentUser(second.systemId))(
        _ shouldBe Some(CurrentUser(second.id, Seq(Grant(Admin.label, None)), isStaff = false))
      )
    }

    "distinguish a known user without valid authorities from an unknown user" in {
      val user      = UserDb(UUID.randomUUID.toString, "", "", "", "", EmployeeStatus, None, None)
      val authority = AuthorityDb(user.id, employeeRole.id)

      runAsyncSequence(
        TableQuery[UserTable].forceInsert(user),
        dao.createQuery(authority),
        dao.invalidateSingle(authority.id)
      )

      async(dao.currentUser(user.systemId))(_ shouldBe Some(CurrentUser(user.id, Seq.empty, isStaff = true)))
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

  protected override def name: String = "authority"

  protected override val dao: AuthorityDao =
    app.injector.instanceOf(classOf[AuthorityDao])
}
