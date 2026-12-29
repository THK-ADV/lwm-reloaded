package dao

import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

import base.PostgresDbSpec
import dao.helper.TableFilter.idFilter
import database._
import database.helper.UserStatus
import database.helper.UserStatus._
import keycloakapi.KeycloakUser
import models._
import security.Grant
import security.LWMRole

final class UserDaoSpec extends PostgresDbSpec {

  import profile.api._

  private val dao          = app.injector.instanceOf(classOf[UserDao])
  private val authorityDao = app.injector.instanceOf(classOf[AuthorityDao])
  private val degreeDao    = app.injector.instanceOf(classOf[DegreeDao])

  private val bachelorPrograms = Map(
    "IFB" -> DegreeDb("Allgemeine Informatik (Bachelor)", "AI"),
    "MIB" -> DegreeDb("Medieninformatik (Bachelor)", "MI"),
    "ITM" -> DegreeDb("IT-Management (Informatik, Ba.)", "ITM"),
    "WII" -> DegreeDb("Wirtschaftsinformatik (Bachelor)", "WI")
  )
  private val List(chosenDegree, otherDegree) = List("IFB", "MIB").map(bachelorPrograms): @unchecked

  private val roles    = LWMRole.all.map(r => RoleDb(r.label))
  private val employee = UserDb("test-employee", "", "", "", EmployeeStatus, None, None)
  private val semester = AbstractDaoSpec.populateSemester(1).head
  private val course   = CourseDb("", "", "", employee.id, 1)
  private val labwork  = LabworkDb("label", "desc", semester.id, course.id, chosenDegree.id)
  private val other    = labwork.copy(label = "other", id = UUID.randomUUID)

  private def student(id: String, degree: DegreeDb = chosenDegree) =
    UserDb(id, s"Last-$id", "First", "mail", StudentStatus, Some("001"), Some(degree.id))

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(
      TableQuery[SemesterTable] += semester,
      TableQuery[UserTable] += employee,
      TableQuery[CourseTable] += course,
      TableQuery[DegreeTable] ++= bachelorPrograms.values,
      TableQuery[LabworkTable] ++= List(labwork, other),
      TableQuery[RoleTable] ++= roles
    )

  "A UserDao" should {

    "embed the degree of a student in atomic reads" in {
      val user = student("atomic")
      runAsyncSequence(TableQuery[UserTable] += user)
      def read(user: UserDb, atomic: Boolean) = dao.get(List(idFilter(user.id)), atomic)

      async(read(user, atomic = false))(_ shouldBe Seq(user.toUniqueEntity))
      async(read(user, atomic = true))(
        _ shouldBe Seq(
          StudentAtom("atomic", "Last-atomic", "First", "mail", "001", chosenDegree.toUniqueEntity, user.id)
        )
      )
      async(read(employee, atomic = true))(_ shouldBe Seq(employee.toUniqueEntity))
    }

    "map CampusID programs to existing degrees and use Sonstiges for unknown or absent programs" in {
      val student = KeycloakUser("First", "Last", "mail", "campus", StudentStatus, List("unknown", "MIB"), Some("001"))
      async(dao.makeUserModel(student)) { user =>
        user.campusId shouldBe student.campusId
        user.registrationId shouldBe Some("001")
        user.enrollment shouldBe Some(bachelorPrograms("MIB").id)
      }
      val fallback = degreeDao.filter(_.label === "Sonstiges").futureValue.head
      for (programs <- List(Nil, List("unknown"), List("DSS"))) {
        async(dao.makeUserModel(student.copy(studyPrograms = programs)))(_.enrollment shouldBe Some(fallback.id))
      }
      degreeDao.filter(_.abbreviation === "unknown").futureValue shouldBe empty
      async(dao.makeUserModel(student.copy(registrationId = None)).failed)(_ shouldBe an[IllegalArgumentException])
    }

    "enrol students in the four supported informatics bachelor programs on login" in {
      for ((code, degree) <- bachelorPrograms) {
        val profile =
          KeycloakUser("First", "Last", "mail", s"bachelor-${degree.id}", StudentStatus, List(code), Some("001"))
        val user = dao.login(profile).futureValue._1
        user shouldBe Student(profile.campusId, "Last", "First", "mail", "001", degree.id, user.id)
      }
    }

    "omit student data for employees and lecturers" in {
      for (status <- List(EmployeeStatus, LecturerStatus)) {
        val profile = KeycloakUser("first", "last", "mail", "staff", status, List("MIB"), Some("123"))
        async(dao.makeUserModel(profile)) { user =>
          user.status shouldBe status
          user.registrationId shouldBe None
          user.enrollment shouldBe None
        }
      }
    }

    "create and update an account together with its basic role" in {
      import security.LWMRole._
      for (
        (status, role) <- List(
          StudentStatus  -> StudentRole,
          EmployeeStatus -> EmployeeRole,
          LecturerStatus -> EmployeeRole
        )
      ) {
        val user = UserDb(s"new-$status", "last", "first", "mail", status, Some("1"), Some(chosenDegree.id))
        for (profile <- List(user, user.copy(lastname = "changed", email = "changed"))) {
          async(dao.createOrUpdateWithBasicAuthority(profile))(_ shouldBe profile)
          async(dao.getSingle(user.id, atomic = false))(_.map(_.lastname) shouldBe Some(profile.lastname))
          async(authorityDao.currentUser(user.campusId))(_.value.grants shouldBe Seq(Grant(role.label, None)))
        }
      }
    }

    "prevent registration from replacing a deactivated account" in {
      val disabled = employee.copy(
        campusId = "Disabled",
        disabledAt = Some(employee.lastModified),
        id = UUID.randomUUID
      )
      val request = employee.copy(campusId = "disabled", id = UUID.randomUUID)
      runAsyncSequence(TableQuery[UserTable].forceInsert(disabled))
      async(dao.createOrUpdateWithBasicAuthority(request).failed)(_ shouldBe AuthorityDao.DisabledUser)
      async(db.run(TableQuery[UserTable].forceInsert(request)).failed)(
        _.asInstanceOf[java.sql.SQLException].getSQLState shouldBe "23505"
      )
    }

    "link by CampusID only and retain the original UUID, system id and unrelated grants through status changes" in {
      import security.LWMRole._
      val legacy = employee.copy(campusId = "Legacy-CID", id = UUID.randomUUID)
      val grant  = AuthorityDb(legacy.id, roles.find(_.label == CourseManager.label).get.id, Some(course.id))
      val admin  = AuthorityDb(legacy.id, roles.find(_.label == Admin.label).get.id)
      runAsyncSequence(
        TableQuery[UserTable].forceInsert(legacy),
        sqlu"""update "USERS" set "SYSTEM_ID" = 'legacy-gm' where "CAMPUS_ID" = 'Legacy-CID'""",
        authorityDao.createBasicAuthorityFor(legacy),
        TableQuery[AuthorityTable].forceInsertAll(List(grant, admin))
      )
      val profile =
        UserDb("legacy-cid", "After", "First", "new", StudentStatus, Some("001"), Some(chosenDegree.id))
      async(dao.createOrUpdateWithBasicAuthority(profile)) { result =>
        result.id shouldBe legacy.id
        result.campusId shouldBe legacy.campusId
      }
      def roleLabels = authorityDao.currentUser(legacy.campusId).futureValue.value.grants.map(_.role).toSet
      roleLabels shouldBe Set(Admin.label, StudentRole.label, CourseManager.label)
      val stored = dao.getSingle(legacy.id, atomic = false).futureValue.value
      stored.lastname shouldBe "After"
      stored shouldBe a[Student]
      async(dao.createOrUpdateWithBasicAuthority(legacy.copy(status = LecturerStatus)))(_ => ())
      roleLabels shouldBe Set(Admin.label, EmployeeRole.label, CourseManager.label)
      runAsync(TableQuery[UserTable].filter(_.id === legacy.id).result.head) { staff =>
        staff.registrationId shouldBe Some("001")
        staff.enrollment shouldBe None
      }
      val unrelated = legacy.copy(campusId = "legacy-gm", id = UUID.randomUUID)
      async(dao.createOrUpdateWithBasicAuthority(unrelated)) { created =>
        created.id shouldBe unrelated.id
        created.campusId shouldBe "legacy-gm"
      }
      runAsync(sql"""select "SYSTEM_ID" from "USERS" where "CAMPUS_ID" = 'Legacy-CID'""".as[String].head)(
        _ shouldBe "legacy-gm"
      )
      runAsync(sql"""select "SYSTEM_ID" is null from "USERS" where "CAMPUS_ID" = 'legacy-gm'""".as[Boolean].head)(
        _ shouldBe true
      )
      authorityDao.currentUser(unrelated.campusId).futureValue.value.grants.map(_.role) shouldBe Seq(
        EmployeeRole.label
      )
    }

    "retain one matching global grant when legacy basic roles overlap" in {
      import security.LWMRole._
      val user                          = employee.copy(campusId = "multiple", id = UUID.randomUUID)
      def grant(role: security.LWMRole) = AuthorityDb(user.id, roles.find(_.label == role.label).get.id)
      val keep                          = grant(EmployeeRole)
      runAsyncSequence(
        TableQuery[UserTable].forceInsert(user),
        TableQuery[AuthorityTable].forceInsertAll(List(keep, grant(StudentRole), grant(Admin)))
      )
      async(dao.createOrUpdateWithBasicAuthority(user))(_ => ())
      val grants = authorityDao.currentUser(user.campusId).futureValue.value.grants
      grants.map(_.role) should contain theSameElementsAs List(Admin.label, EmployeeRole.label)
      runAsync(TableQuery[AuthorityTable].filter(_.id === keep.id).exists.result)(_ shouldBe true)
    }

    "repair stale basic roles without reviving revoked access or rewriting unchanged profiles" in {
      import security.LWMRole._
      val stale   = employee.copy(campusId = "stale", id = UUID.randomUUID)
      val oldRole = AuthorityDb(stale.id, roles.find(_.label == StudentRole.label).get.id)
      runAsyncSequence(TableQuery[UserTable].forceInsert(stale), TableQuery[AuthorityTable].forceInsert(oldRole))
      def grants = authorityDao.currentUser("stale").futureValue.value.grants.map(_.role)
      grants shouldBe empty
      async(
        dao.createOrUpdateWithBasicAuthority(
          stale.copy(lastModified = java.sql.Timestamp.valueOf("2001-01-01 01:00:00"))
        )
      ) {
        _.lastModified shouldBe stale.lastModified
      }
      grants shouldBe Seq(EmployeeRole.label)
      runAsyncSequence(authorityDao.deleteSingle(oldRole.id))
      async(dao.createOrUpdateWithBasicAuthority(stale))(_ => ())
      grants shouldBe empty
    }

    "reject a targeted sync if the CampusID was reassigned or the original user disappeared" in {
      val profile = employee.copy(campusId = "cid-sync", id = UUID.randomUUID)
      val oldId   = Some(UUID.randomUUID)
      async(dao.createOrUpdateWithBasicAuthority(profile, oldId).failed)(_ shouldBe AuthorityDao.AmbiguousUser)
      authorityDao.currentUser(profile.campusId).futureValue shouldBe None
      runAsyncSequence(TableQuery[UserTable].forceInsert(profile))
      async(dao.createOrUpdateWithBasicAuthority(profile.copy(lastname = "changed"), oldId).failed)(
        _ shouldBe AuthorityDao.AmbiguousUser
      )
      dao.getSingle(profile.id, atomic = false).futureValue.value.lastname shouldBe profile.lastname
    }

    "roll back the entire registration if its basic role is missing" in {
      val user  = employee.copy(campusId = "rollback", id = UUID.randomUUID)
      val role  = roles.find(_.label == security.LWMRole.EmployeeRole.label).get
      val label = TableQuery[RoleTable].filter(_.id === role.id).map(_.label)
      runAsyncSequence(label.update("unavailable"))
      try {
        async(dao.createOrUpdateWithBasicAuthority(user).failed)(_.getMessage should include("duplicate role"))
        authorityDao.currentUser(user.campusId).futureValue shouldBe None
      } finally runAsyncSequence(label.update(role.label))
    }

    "serialize concurrent first logins and create one account with one basic role" in {
      val user          = employee.copy(campusId = "parallel")
      val registrations =
        Future.sequence(List.fill(4)(dao.createOrUpdateWithBasicAuthority(user.copy(id = UUID.randomUUID))))
      async(registrations) { results =>
        results.map(_.id).distinct should have size 1
      }
      runAsync(dao.tableQuery.filter(_.campusId === "parallel").length.result)(_ shouldBe 1)
      authorityDao.currentUser("parallel").futureValue.value.grants should have size 1
    }

    "accept a partner of the same degree, who has to choose the requester for the same labwork as well" in {
      val requester = student("requester")
      val friend    = student("friend")
      val elsewhere = student("elsewhere")
      val busy      = student("busy")
      val quiet     = student("quiet")
      val foreign   = student("foreign", otherDegree)
      val left      = student("left").copy(disabledAt = Some(employee.lastModified))
      val choices   = List((friend, labwork, requester), (elsewhere, other, requester), (busy, labwork, friend)).map {
        case (applicant, labwork, chosen) => LabworkApplicationDb(labwork.id, applicant.id, Set(chosen.id))
      }
      runAsyncSequence(
        TableQuery[UserTable] ++= List(requester, friend, elsewhere, busy, quiet, foreign, left),
        TableQuery[LabworkApplicationTable] ++= choices,
        TableQuery[LabworkApplicationFriendTable] ++=
          choices.flatMap(a => a.friends.map(LabworkApplicationFriend(a.id, _)))
      )

      List(
        "FRIEND"          -> Some(("friend", true)),
        "elsewhere"       -> Some(("elsewhere", false)),
        "busy"            -> Some(("busy", false)),
        "quiet"           -> Some(("quiet", false)),
        "foreign"         -> None,
        "left"            -> None,
        employee.campusId -> None,
        "unknown"         -> None
      ).foreach {
        case (campusId, result) => async(dao.buddy(requester.id, campusId, labwork.id))(_ shouldBe result)
      }
    }
  }
}
