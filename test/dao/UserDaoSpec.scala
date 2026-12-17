package dao

import java.util.UUID

import scala.concurrent.Future

import dao.helper.DBResult
import dao.helper.TableFilter.idFilter
import dao.UserDao._
import database._
import database.helper.LdapUserStatus
import database.helper.LdapUserStatus._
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

    def studentAttributes(status: LdapUserStatus, number: Int) = {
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
        i.toString,
        status,
        regId,
        enrollment
      )
    }.toList
  }

  val chosenDegree = degrees.last

  val semester = populateSemester(1).head

  val employee = UserDb("", "", "", "", "", EmployeeStatus, None, None)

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
          u.systemId,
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
      val employeeAtom = employee.map(e => Employee(e.systemId, e.campusId, e.lastname, e.firstname, e.email, e.id))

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
        dbUser.filter(_.systemId == "10").map(_.toUniqueEntity)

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
            systemIdFilter("10")
          ),
          atomic = false
        )
      )(_ should contain theSameElementsAs possibleUsers3)

      async(
        dao.get(
          List(
            lastnameFilter("3"),
            systemIdFilter("4")
          ),
          atomic = false
        )
      )(_.isEmpty shouldBe true)
    }

    "make a student by given properties" in {
      val degree = degrees(nextInt(maxDegrees))
      val res    = dao.makeUserModel(
        "make student systemId",
        "make student campusId",
        "make student last",
        "make student first",
        "make student email",
        StudentStatus.label,
        Some("make student regId"),
        Some(degree.abbreviation)
      )

      async(res) { user =>
        user.systemId shouldBe "make student systemId"
        user.campusId shouldBe "make student campusId"
        user.lastname shouldBe "make student last"
        user.firstname shouldBe "make student first"
        user.email shouldBe "make student email"
        user.status shouldBe StudentStatus
        user.registrationId.value shouldBe "make student regId"
        user.enrollment.value shouldBe degree.id
      }
    }

    "fail to make any user if properties are wrong" in {
      val query1 = dao.makeUserModel(
        "make student systemId",
        "make student campusId",
        "make student last",
        "make student first",
        "make student email",
        StudentStatus.label,
        None,
        None
      )
      val query2 = dao.makeUserModel(
        "make student systemId",
        "make student campusId",
        "make student last",
        "make student first",
        "make student email",
        StudentStatus.label,
        Some("x"),
        None
      )
      val query3 = dao.makeUserModel(
        "make student systemId",
        "make student campusId",
        "make student last",
        "make student first",
        "make student email",
        StudentStatus.label,
        None,
        Some("x")
      )

      List(query1, query2, query3).foreach { action =>
        async(action.failed)(
          _.getLocalizedMessage.containsSlice(
            "must have a associated registration-id and degree abbreviation"
          ) shouldBe true
        )
      }
    }

    "fail to make a student if status is wrong" in {
      val degree = degrees(nextInt(maxDegrees))
      val query  = dao.makeUserModel(
        "make student systemId",
        "make student campusId",
        "make student last",
        "make student first",
        "make student email",
        "bad status",
        Some("make student regId"),
        Some(degree.abbreviation)
      )

      async(query.failed) { throwable =>
        throwable.getLocalizedMessage.containsSlice("status") shouldBe true
      }
    }

    "create a degree if abbreviation is not found" in {
      val query = for {
        user <- dao.makeUserModel(
          "make student systemId",
          "make student campusId",
          "make student last",
          "make student first",
          "make student email",
          StudentStatus.label,
          Some("make student regId"),
          Some("unknown abbrev")
        )
        degree <- degreeDao.getSingle(user.enrollment.get)
      } yield (user, degree.get)

      async(query) {
        case (user, degree) =>
          user.systemId shouldBe "make student systemId"
          user.campusId shouldBe "make student campusId"
          user.lastname shouldBe "make student last"
          user.firstname shouldBe "make student first"
          user.email shouldBe "make student email"
          user.status shouldBe StudentStatus
          user.registrationId shouldBe Some("make student regId")
          user.enrollment shouldBe Some(degree.id)
      }
    }

    "make a employee by given properties" in {
      val query = dao.makeUserModel(
        "make employee systemId",
        "make employee campusId",
        "make employee last",
        "make employee first",
        "make employee email",
        EmployeeStatus.label,
        None,
        None
      )

      async(query) { user =>
        user.systemId shouldBe "make employee systemId"
        user.campusId shouldBe "make employee campusId"
        user.lastname shouldBe "make employee last"
        user.firstname shouldBe "make employee first"
        user.email shouldBe "make employee email"
        user.status shouldBe EmployeeStatus
        user.registrationId shouldBe None
        user.enrollment shouldBe None
      }
    }

    "make a lecturer by given properties" in {
      val query = dao.makeUserModel(
        "make lecturer systemId",
        "make lecturer campusId",
        "make lecturer last",
        "make lecturer first",
        "make lecturer email",
        LecturerStatus.label,
        None,
        None
      )

      async(query) { user =>
        user.systemId shouldBe "make lecturer systemId"
        user.campusId shouldBe "make lecturer campusId"
        user.lastname shouldBe "make lecturer last"
        user.firstname shouldBe "make lecturer first"
        user.email shouldBe "make lecturer email"
        user.status shouldBe LecturerStatus
        user.registrationId shouldBe None
        user.enrollment shouldBe None
      }
    }

    /* "create a student with dedicated basic authority" in {
       val degree = degrees(nextInt(maxDegrees))
       val user = UserDb("student systemId", "student last", "student first", "student email", StudentStatus, Some("regId"), Some(degree.id))

       async(dao.createOrUpdateWithBasicAuthority(user)) {
         case (createdUser, createdAuth) =>
           createdUser shouldBe user
           createdAuth.user shouldBe user.id
           createdAuth.course shouldBe empty
       }
     }

     "create a employee with dedicated basic authority" in {
       val user = UserDb("employee systemId", "employee last", "employee first", "employee email", EmployeeStatus, None, None)

       async(dao.createOrUpdateWithBasicAuthority(user)) {
         case (createdUser, createdAuth) =>
           createdUser shouldBe user
           createdAuth.user shouldBe user.id
           createdAuth.course shouldBe empty
       }
     }

     "create a lecturer with dedicated basic authority" in {
       val user = UserDb("lecturer systemId", "lecturer last", "lecturer first", "lecturer email", LecturerStatus, None, None)

       async(dao.createWithBasicAuthorityQuery(user)) {
         case (createdUser, createdAuth) =>
           createdUser shouldBe user
           createdAuth.user shouldBe user.id
           createdAuth.course shouldBe empty
       }
     }*/

    "create and update student with dedicated basic authority" in {
      val degree = degrees(nextInt(maxDegrees))

      val user = UserDb(
        "another student systemId",
        "another student campusId",
        "another student last",
        "another student first",
        "another student email",
        StudentStatus,
        Some("another regId"),
        Some(degree.id)
      )
      async(dao.createOrUpdateWithBasicAuthority(user))(
        _ shouldBe DBResult.Created(user)
      )

      val updated = user.copy(
        lastname = "updated student last",
        email = "updated student email"
      )
      async(dao.createOrUpdateWithBasicAuthority(updated))(
        _ shouldBe DBResult.Updated(updated)
      )
    }

    "create and update employee with dedicated basic authority" in {
      val user = UserDb(
        "another employee systemId",
        "another employee campusId",
        "another employee last",
        "another employee first",
        "another employee email",
        EmployeeStatus,
        None,
        None
      )
      async(dao.createOrUpdateWithBasicAuthority(user))(
        _ shouldBe DBResult.Created(user)
      )

      val updated = user.copy(
        lastname = "updated employee last",
        email = "updated employee email"
      )
      async(dao.createOrUpdateWithBasicAuthority(updated))(
        _ shouldBe DBResult.Updated(updated)
      )
    }

    "create and update lecturer with dedicated basic authority" in {
      val user = UserDb(
        "another lecturer systemId",
        "another lecturer campusId",
        "another lecturer last",
        "another lecturer first",
        "another lecturer email",
        LecturerStatus,
        None,
        None
      )
      async(dao.createOrUpdateWithBasicAuthority(user))(
        _ shouldBe DBResult.Created(user)
      )

      val updated = user.copy(
        lastname = "updated lecturer last",
        email = "updated lecturer email"
      )
      async(dao.createOrUpdateWithBasicAuthority(updated))(
        _ shouldBe DBResult.Updated(updated)
      )
    }

    "prevent registration from replacing a deactivated account" in {
      val disabled =
        employee.copy(systemId = "Disabled", invalidated = Some(employee.lastModified), id = UUID.randomUUID)
      runAsyncSequence(TableQuery[UserTable].forceInsert(disabled))
      async(
        dao
          .createOrUpdateWithBasicAuthority(
            "disabled",
            "campus",
            "last",
            "first",
            "mail",
            EmployeeStatus.label,
            None,
            None
          )
          .failed
      )(_ shouldBe AuthorityDao.InvalidatedUser)
      async(dao.getBySystemId("disabled", atomic = false))(_ shouldBe None)
    }

    "update a known user by the attributes of a token" in {
      def login(lastname: String) =
        dao.createOrUpdateWithBasicAuthority(
          "token systemId",
          "token campusId",
          lastname,
          "token first",
          "token email",
          EmployeeStatus.label,
          None,
          None
        )

      val users = for {
        created <- login("before")
        updated <- login("after")
        stored  <- dao.getBySystemId("token systemId", atomic = false)
      } yield (created.entity, updated, stored.value)

      async(users) {
        case (created, updated, stored) =>
          updated shouldBe a[DBResult.Updated[?]]
          updated.entity.id shouldBe created.id
          stored shouldBe created.copy(lastname = "after").toUniqueEntity
      }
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
      async(dao.buddyResult(student.id, buddy.systemId, labwork.id))(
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
      async(dao.buddyResult(student.id, buddy.systemId, labwork.id))(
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
      async(dao.buddyResult(student.id, buddy.systemId, labwork.id))(
        _ shouldBe Almost(buddy.toUniqueEntity)
      )
    }
  }

  protected override def dependencies: DBIOAction[Unit, NoStream, Write] =
    DBIO.seq(
      TableQuery[SemesterTable].forceInsert(semester),
      TableQuery[UserTable].forceInsert(employee),
      TableQuery[CourseTable].forceInsert(course),
      TableQuery[DegreeTable].forceInsertAll(degrees),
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
      "delete",
      StudentStatus,
      Some("regId"),
      Some(degrees.head.id)
    )

  protected override val invalidDuplicateOfDbEntity: UserDb =
    dbEntity.copy(id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: UserDb =
    dbEntity.copy(systemId = "new SystemId")

  protected override val validUpdateOnDbEntity: UserDb =
    dbEntity.copy(lastname = "married", enrollment = Some(degrees.last.id))

  protected override val dbEntities: List[UserDb] = dbUser

  protected override val lwmAtom: User = StudentAtom(
    dbEntity.systemId,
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
