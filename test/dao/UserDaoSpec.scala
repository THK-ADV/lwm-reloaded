package dao

import java.util.UUID

import scala.concurrent.Future

import dao.helper.TableFilter.idFilter
import dao.UserDao._
import database._
import database.helper.UserStatus
import database.helper.UserStatus._
import keycloakapi.KeycloakUser
import models._
import models.helper.Allowed
import models.helper.Almost
import models.helper.Denied
import models.helper.NotExisting
import slick.dbio.Effect.Write

final class UserDaoSpec extends AbstractDaoSpec[UserTable, UserDb, User] {

  import scala.concurrent.ExecutionContext.Implicits.global
  import scala.util.Random.nextInt

  import AbstractDaoSpec._
  import slick.jdbc.PostgresProfile.api._

  val maxUser    = 200
  val maxDegrees = 3

  val degrees: List[DegreeDb] = {
    (0 until maxDegrees).map(i => DegreeDb(i.toString, i.toString)).toList
  }

  val dbUser: List[UserDb] = {
    def randomStatus =
      scala.util.Random
        .shuffle(List(StudentStatus, EmployeeStatus, LecturerStatus))
        .head

    def studentAttributes(status: UserStatus, number: Int) = {
      if (status == StudentStatus)
        (Some(number.toString), Some(degrees(nextInt(maxDegrees)).id))
      else
        (None, None)
    }

    (0 until maxUser).map { i =>
      val status              = randomStatus
      val (regId, enrollment) = studentAttributes(status, i)

      UserDb(
        i.toString,
        i.toString,
        i.toString,
        i.toString,
        status,
        regId,
        enrollment
      )
    }.toList
  }

  val chosenDegree             = degrees.last
  private val bachelorPrograms = Map(
    "IFB" -> DegreeDb("Allgemeine Informatik (Bachelor)", "AI"),
    "MIB" -> DegreeDb("Medieninformatik (Bachelor)", "MI"),
    "ITM" -> DegreeDb("IT-Management (Informatik, Ba.)", "ITM"),
    "WII" -> DegreeDb("Wirtschaftsinformatik (Bachelor)", "WI")
  )

  val semester = populateSemester(1).head

  val employee = UserDb("test-employee", "", "", "", EmployeeStatus, None, None)

  val course = CourseDb("", "", "", employee.id, 1)

  val labwork =
    LabworkDb("label", "desc", semester.id, course.id, chosenDegree.id)

  val otherLabwork = labwork.copy(id = UUID.randomUUID)

  "A UserServiceSpec " should {

    "return a user by id (either atomic or non atomic)" in {
      val student     = dbUser.find(_.status == StudentStatus)
      val studentAtom = student.map { u =>
        val d = u.enrollment
          .flatMap(id => degrees.find(_.id == id))
          .get
          .toUniqueEntity
        StudentAtom(
          u.campusId,
          u.lastname,
          u.firstname,
          u.email,
          u.registrationId.get,
          d,
          u.id
        )
      }

      val employee     = dbUser.find(_.status == EmployeeStatus)
      val employeeAtom = employee.map(e => Employee(e.campusId, e.lastname, e.firstname, e.email, e.id))

      async(dao.get(List(idFilter(student.get.id)), atomic = false))(
        _.headOption shouldBe student.map(_.toUniqueEntity)
      )
      async(dao.get(List(idFilter(employee.get.id)), atomic = false))(
        _.headOption shouldBe employee.map(_.toUniqueEntity)
      )
      async(dao.get(List(idFilter(studentAtom.get.id))))(
        _.headOption shouldBe studentAtom
      )
      async(dao.get(List(idFilter(employeeAtom.get.id))))(
        _.headOption shouldBe employeeAtom
      )
    }

    "filter users by certain attributes" in {
      val degree         = degrees(nextInt(maxDegrees))
      val possibleUsers1 = dbUser
        .filter(u => u.status == StudentStatus && u.enrollment.get == degree.id)
        .map(_.toUniqueEntity)
      val possibleUsers2 = dbUser
        .filter(u => u.lastname.contains("5"))
        .map(_.toUniqueEntity)
      val possibleUsers3 =
        dbUser.filter(_.campusId == "10").map(_.toUniqueEntity)

      async(
        dao.get(
          List(
            statusFilter(StudentStatus),
            enrollmentFilter(degree.id)
          ),
          atomic = false
        )
      )(_ should contain theSameElementsAs possibleUsers1)

      async(
        dao.get(
          List(
            lastnameFilter("5")
          ),
          atomic = false
        )
      )(_ should contain theSameElementsAs possibleUsers2)

      async(
        dao.get(
          List(
            campusIdFilter("10")
          ),
          atomic = false
        )
      )(_ should contain theSameElementsAs possibleUsers3)

      async(
        dao.get(
          List(
            lastnameFilter("3"),
            campusIdFilter("4")
          ),
          atomic = false
        )
      )(_.isEmpty shouldBe true)
    }

    "map CampusID programs to existing degrees and use Sonstiges for unknown or absent programs" in {
      val student = KeycloakUser("First", "Last", "mail", "campus", StudentStatus, List("unknown", "MIB"), Some("001"))
      async(dao.makeUserModel(student)) { user =>
        user.campusId shouldBe student.campusId
        user.registrationId shouldBe Some("001")
        user.enrollment shouldBe Some(bachelorPrograms("MIB").id)
      }
      val fallback = degreeDao.getSingleWhere(_.label === "Sonstiges").futureValue.value
      for (programs <- List(Nil, List("unknown"), List("DSS"))) {
        async(dao.makeUserModel(student.copy(studyPrograms = programs)))(_.enrollment shouldBe Some(fallback.id))
      }
      degreeDao.getSingleWhere(_.abbreviation === "unknown").futureValue shouldBe None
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

    "create and update student with dedicated basic authority" in {
      val degree = degrees(nextInt(maxDegrees))

      val user = UserDb(
        "another student campusId",
        "another student last",
        "another student first",
        "another student email",
        StudentStatus,
        Some("another regId"),
        Some(degree.id)
      )
      async(dao.createOrUpdateWithBasicAuthority(user))(
        _ shouldBe user
      )

      val updated = user.copy(
        lastname = "updated student last",
        email = "updated student email"
      )
      async(dao.createOrUpdateWithBasicAuthority(updated))(
        _ shouldBe updated
      )
    }

    "create and update employee with dedicated basic authority" in {
      val user = UserDb(
        "another employee campusId",
        "another employee last",
        "another employee first",
        "another employee email",
        EmployeeStatus,
        None,
        None
      )
      async(dao.createOrUpdateWithBasicAuthority(user))(
        _ shouldBe user
      )

      val updated = user.copy(
        lastname = "updated employee last",
        email = "updated employee email"
      )
      async(dao.createOrUpdateWithBasicAuthority(updated))(
        _ shouldBe updated
      )
    }

    "create and update lecturer with dedicated basic authority" in {
      val user = UserDb(
        "another lecturer campusId",
        "another lecturer last",
        "another lecturer first",
        "another lecturer email",
        LecturerStatus,
        None,
        None
      )
      async(dao.createOrUpdateWithBasicAuthority(user))(
        _ shouldBe user
      )

      val updated = user.copy(
        lastname = "updated lecturer last",
        email = "updated lecturer email"
      )
      async(dao.createOrUpdateWithBasicAuthority(updated))(
        _ shouldBe updated
      )
    }

    "prevent registration from replacing a deactivated or ambiguous account" in {
      val disabled = employee.copy(
        campusId = "Disabled",
        invalidated = Some(employee.lastModified),
        id = UUID.randomUUID
      )
      val request = employee.copy(campusId = "disabled", id = UUID.randomUUID)
      runAsyncSequence(TableQuery[UserTable].forceInsert(disabled))
      async(dao.createOrUpdateWithBasicAuthority(request).failed)(_ shouldBe AuthorityDao.InvalidatedUser)
      async(db.run(TableQuery[UserTable].forceInsert(request)).failed)(
        _.asInstanceOf[java.sql.SQLException].getSQLState shouldBe "23505"
      )
      withLegacyCampusIds {
        runAsyncSequence(TableQuery[UserTable].forceInsert(request))
        try async(dao.createOrUpdateWithBasicAuthority(request).failed)(_ shouldBe AuthorityDao.AmbiguousUser)
        finally runAsyncSequence(TableQuery[UserTable].filter(_.id === request.id).delete)
      }
    }

    "link by CampusID only and retain the original UUID, system id and unrelated grants through status changes" in {
      import security.LWMRole._
      val legacy = employee.copy(campusId = "Legacy-CID", id = UUID.randomUUID)
      val grant  = AuthorityDb(legacy.id, roles.find(_.label == CourseManager.label).get.id, Some(course.id))
      val admin  = AuthorityDb(legacy.id, roles.find(_.label == Admin.label).get.id)
      runAsyncSequence(
        TableQuery[UserTable].forceInsert(legacy),
        sqlu"""update "USERS" set "SYSTEM_ID" = 'legacy-gm' where "CAMPUS_ID" = 'Legacy-CID'""",
        dao.authorityDao.createBasicAuthorityFor(legacy),
        TableQuery[AuthorityTable].forceInsertAll(List(grant, admin))
      )
      val profile =
        UserDb("legacy-cid", "After", "First", "new", StudentStatus, Some("001"), Some(chosenDegree.id))
      async(dao.createOrUpdateWithBasicAuthority(profile)) { result =>
        result.id shouldBe legacy.id
        result.campusId shouldBe legacy.campusId
      }
      def roleLabels = dao.authorityDao.currentUser(legacy.campusId).futureValue.value.grants.map(_.role).toSet
      roleLabels shouldBe Set(Admin.label, StudentRole.label, CourseManager.label)
      val stored = dao.getSingle(legacy.id, atomic = false).futureValue.value
      stored.lastname shouldBe "After"
      stored.status shouldBe StudentStatus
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
      dao.authorityDao.currentUser(unrelated.campusId).futureValue.value.grants.map(_.role) shouldBe Seq(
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
      val grants = dao.authorityDao.currentUser(user.campusId).futureValue.value.grants
      grants.map(_.role) should contain theSameElementsAs List(Admin.label, EmployeeRole.label)
      runAsync(TableQuery[AuthorityTable].filter(_.id === keep.id).map(_.invalidated).result.head)(_ shouldBe None)
    }

    "repair stale basic roles without reviving revoked access or rewriting unchanged profiles" in {
      import security.LWMRole._
      val stale   = employee.copy(campusId = "stale", id = UUID.randomUUID)
      val oldRole = AuthorityDb(stale.id, roles.find(_.label == StudentRole.label).get.id)
      runAsyncSequence(TableQuery[UserTable].forceInsert(stale), TableQuery[AuthorityTable].forceInsert(oldRole))
      def grants = dao.authorityDao.currentUser("stale").futureValue.value.grants.map(_.role)
      grants shouldBe empty
      async(
        dao.createOrUpdateWithBasicAuthority(
          stale.copy(lastModified = java.sql.Timestamp.valueOf("2001-01-01 01:00:00"))
        )
      ) {
        _.lastModified shouldBe stale.lastModified
      }
      grants shouldBe Seq(EmployeeRole.label)
      runAsyncSequence(dao.authorityDao.invalidateSingle(oldRole.id))
      async(dao.createOrUpdateWithBasicAuthority(stale))(_ => ())
      grants shouldBe empty
    }

    "reject a targeted sync if the CampusID was reassigned or the original user disappeared" in {
      val profile = employee.copy(campusId = "cid-sync", id = UUID.randomUUID)
      val oldId   = Some(UUID.randomUUID)
      async(dao.createOrUpdateWithBasicAuthority(profile, oldId).failed)(_ shouldBe AuthorityDao.AmbiguousUser)
      dao.authorityDao.currentUser(profile.campusId).futureValue shouldBe None
      runAsyncSequence(TableQuery[UserTable].forceInsert(profile))
      async(dao.createOrUpdateWithBasicAuthority(profile.copy(lastname = "changed"), oldId).failed)(
        _ shouldBe AuthorityDao.AmbiguousUser
      )
      dao.getSingle(profile.id, atomic = false).futureValue.value.lastname shouldBe profile.lastname
    }

    "roll back the entire registration if its basic role is missing" in {
      val user        = employee.copy(campusId = "rollback", id = UUID.randomUUID)
      val role        = roles.find(_.label == security.LWMRole.EmployeeRole.label).get
      val invalidated = TableQuery[RoleTable].filter(_.id === role.id).map(_.invalidated)
      runAsyncSequence(invalidated.update(Some(role.lastModified)))
      try {
        async(dao.createOrUpdateWithBasicAuthority(user).failed)(_ shouldBe an[IllegalStateException])
        dao.authorityDao.currentUser(user.campusId).futureValue shouldBe None
      } finally runAsyncSequence(invalidated.update(None))
    }

    "serialize concurrent first logins and create one account with one basic role" in {
      val user          = employee.copy(campusId = "parallel")
      val registrations =
        Future.sequence(List.fill(4)(dao.createOrUpdateWithBasicAuthority(user.copy(id = UUID.randomUUID))))
      async(registrations) { results =>
        results.map(_.id).distinct should have size 1
      }
      runAsync(dao.tableQuery.filter(_.campusId === "parallel").length.result)(_ shouldBe 1)
      dao.authorityDao.currentUser("parallel").futureValue.value.grants should have size 1
    }

    "deny buddy requests properly" in {
      val student = dbUser
        .find(u => u.status == StudentStatus && u.enrollment.contains(chosenDegree.id))
        .get
      val buddy = dbUser
        .find(u => u.status == StudentStatus && !u.enrollment.contains(chosenDegree.id))
        .get
      val invalidBuddy = "not in system"

      async(dao.buddyResult(student.id, invalidBuddy, labwork.id))(
        _ shouldBe NotExisting(invalidBuddy)
      )
      async(dao.buddyResult(student.id, buddy.campusId, labwork.id))(
        _ shouldBe Denied(buddy.toUniqueEntity)
      )
    }

    "allow a buddy request" in {
      val student = dbUser
        .find(u => u.status == StudentStatus && u.enrollment.contains(chosenDegree.id))
        .get
      val buddy = dbUser
        .find(u =>
          u.status == StudentStatus && u.enrollment
            .contains(chosenDegree.id) && u.id != student.id
        )
        .get
      val someoneElse = dbUser
        .find(u =>
          u.status == StudentStatus && u.enrollment.contains(
            chosenDegree.id
          ) && !List(student.id, buddy.id).contains(u.id)
        )
        .get
      val someoneElse2 = dbUser
        .find(u =>
          u.status == StudentStatus && u.enrollment.contains(
            chosenDegree.id
          ) && !List(student.id, buddy.id, someoneElse.id).contains(u.id)
        )
        .get

      val lapps = List(
        LabworkApplicationDb(labwork.id, someoneElse.id, Set(someoneElse2.id)),
        LabworkApplicationDb(labwork.id, someoneElse2.id, Set(someoneElse.id)),
        LabworkApplicationDb(labwork.id, buddy.id, Set(student.id))
      )

      async(dao.labworkApplicationDao.createMany(lapps))(_ should not be empty)
      async(dao.buddyResult(student.id, buddy.campusId, labwork.id))(
        _ shouldBe Allowed(buddy.toUniqueEntity)
      )
      async(Future.traverse(lapps)(l => dao.labworkApplicationDao.invalidate(l.id)))(
        _.size shouldBe lapps.size
      )
    }

    "almost allow a buddy request" in {
      val student = dbUser
        .find(u => u.status == StudentStatus && u.enrollment.contains(chosenDegree.id))
        .get
      val buddy = dbUser
        .find(u =>
          u.status == StudentStatus && u.enrollment
            .contains(chosenDegree.id) && u.id != student.id
        )
        .get
      val someoneElse = dbUser
        .find(u =>
          u.status == StudentStatus && u.enrollment.contains(
            chosenDegree.id
          ) && !List(student.id, buddy.id).contains(u.id)
        )
        .get
      val someoneElse2 = dbUser
        .find(u =>
          u.status == StudentStatus && u.enrollment.contains(
            chosenDegree.id
          ) && !List(student.id, buddy.id, someoneElse.id).contains(u.id)
        )
        .get

      val lapps = List(
        LabworkApplicationDb(labwork.id, someoneElse.id, Set(someoneElse2.id)),
        LabworkApplicationDb(labwork.id, someoneElse2.id, Set(someoneElse.id)),
        LabworkApplicationDb(otherLabwork.id, buddy.id, Set(student.id))
      )

      async(dao.labworkApplicationDao.createMany(lapps))(_ should not be empty)
      async(dao.buddyResult(student.id, buddy.campusId, labwork.id))(
        _ shouldBe Almost(buddy.toUniqueEntity)
      )
    }
  }

  protected override def dependencies: DBIOAction[Unit, NoStream, Write] =
    DBIO.seq(
      TableQuery[SemesterTable].forceInsert(semester),
      TableQuery[UserTable].forceInsert(employee),
      TableQuery[CourseTable].forceInsert(course),
      TableQuery[DegreeTable].forceInsertAll(degrees ++ bachelorPrograms.values),
      TableQuery[LabworkTable].forceInsertAll(List(labwork, otherLabwork)),
      TableQuery[RoleTable].forceInsertAll(roles)
    )

  protected override def name: String = "user"

  protected override val dbEntity: UserDb =
    UserDb(
      "delete",
      "delete",
      "delete",
      "delete",
      StudentStatus,
      Some("regId"),
      Some(degrees.head.id)
    )

  protected override val invalidDuplicateOfDbEntity: UserDb =
    dbEntity.copy(id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: UserDb =
    dbEntity.copy(campusId = "new CampusId")

  protected override val validUpdateOnDbEntity: UserDb =
    dbEntity.copy(lastname = "married", enrollment = Some(degrees.last.id))

  protected override val dbEntities: List[UserDb] = dbUser

  protected override val lwmAtom: User = StudentAtom(
    dbEntity.campusId,
    dbEntity.lastname,
    dbEntity.firstname,
    dbEntity.email,
    dbEntity.registrationId.get,
    degrees.find(_.id == dbEntity.enrollment.get).get.toUniqueEntity,
    dbEntity.id
  )

  protected override val dao: UserDao =
    app.injector.instanceOf(classOf[UserDao])

  val degreeDao: DegreeDao = app.injector.instanceOf(classOf[DegreeDao])
}
