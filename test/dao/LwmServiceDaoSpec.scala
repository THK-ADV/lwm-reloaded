package dao

import java.util.UUID

import scala.concurrent.Future

import base.DateGenerator
import base.PostgresDbSpec
import controllers.serviceResource.ExplicitEvaluationType
import dao.helper.NoEntityFound
import dao.helper.TableFilter.labworkFilter
import dao.helper.TableFilter.userFilter
import database._
import database.helper.LdapUserStatus.StudentStatus
import models.LabworkApplication
import models.ReportCardEntry
import slick.dbio.DBIOAction
import slick.dbio.Effect
import slick.dbio.NoStream
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateConverter
import utils.date.DateTimeOps.LocalTimeConverter

class LwmServiceDaoSpec extends PostgresDbSpec with DateGenerator {
  import scala.concurrent.ExecutionContext.Implicits.global

  val dao                   = app.injector.instanceOf(classOf[LwmServiceDao])
  val groupDap              = app.injector.instanceOf(classOf[GroupDao])
  val reportCardEntryDao    = app.injector.instanceOf(classOf[ReportCardEntryDao])
  val labworkApplicationDao =
    app.injector.instanceOf(classOf[LabworkApplicationDao])

  private val rooms     = AbstractDaoSpec.rooms
  private val degrees   = AbstractDaoSpec.populateDegrees(2)
  private val students  = AbstractDaoSpec.populateStudents(100)(degrees)
  private val employees = AbstractDaoSpec.employees
  private val users     = employees ++ students
  private val semesters = AbstractDaoSpec.populateSemester(1)
  private val courses   = AbstractDaoSpec.populateCourses(1)(employees)(_ => 1)
  private val labworks  =
    AbstractDaoSpec.populateLabworks(3)(semesters, courses, degrees)
  private val applications = AbstractDaoSpec.populateLabworkApplications(
    students.size,
    withFriends = true
  )(labworks, students)

  protected override def beforeEach(): Unit = {
    super.beforeEach()

    val clear = for {
      gs   <- groupDap.get()
      _    <- Future.traverse(gs)(g => groupDap.invalidate(g.id))
      crds <- reportCardEntryDao.get()
      _    <- Future.traverse(crds)(c => reportCardEntryDao.invalidate(c.id))
    } yield ()

    async(clear)(_ => ())
  }

  "A LwmServiceDao" should {

    "insert a student into an existing group even if an application exists" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      val groups            = createGroups
      val reportCardEntries =
        createReportCardEntries(groups).filterNot(_.labwork == labwork.id)
      val application = LabworkApplicationDb(labwork.id, student.id, Set.empty)

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())
      async(reportCardEntryDao.createMany(reportCardEntries))(_ => ())
      async(labworkApplicationDao.create(application))(_ => ())

      val destGrp = groups.find(_.labwork == labwork.id).get

      async(dao.insertStudentToGroup(labwork.course, student.id, labwork.id, destGrp.id))(_ shouldBe 0)
      groupsOf(student.id, labwork.id)(_ shouldBe Seq(destGrp.id))
      applicationsOf(student.id, labwork.id)(_ shouldBe Seq(application.toUniqueEntity))
    }

    "insert a student into an existing group by creating a new application" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      val added = GroupDb(
        "foo",
        labworks.find(_.id != labwork.id).get.id,
        Set(student.id)
      )
      val groups            = createGroups :+ added
      val reportCardEntries =
        createReportCardEntries(groups).filterNot(_.labwork == labwork.id)

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())
      async(reportCardEntryDao.createMany(reportCardEntries))(_ => ())

      val destGrp = groups.find(_.labwork == labwork.id).get

      async(dao.insertStudentToGroup(labwork.course, student.id, labwork.id, destGrp.id))(_ shouldBe 0)
      groupsOf(student.id, labwork.id)(_ shouldBe Seq(destGrp.id))
      applicationsOf(student.id, labwork.id)(_.map(_.friends) shouldBe Seq(Set.empty))
    }

    "insert a student into an existing group by creating a new application and copying reportCardEntries" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      val groups            = createGroups
      val reportCardEntries = createReportCardEntries(groups)

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())
      async(reportCardEntryDao.createMany(reportCardEntries))(_ => ())

      val destGrp = groups.find(_.labwork == labwork.id).get

      async(dao.insertStudentToGroup(labwork.course, student.id, labwork.id, destGrp.id))(_ shouldBe 4)
      groupsOf(student.id, labwork.id)(_ shouldBe Seq(destGrp.id))
      applicationsOf(student.id, labwork.id)(_.map(_.friends) shouldBe Seq(Set.empty))
      cardsOf(student.id, labwork.id) { copies =>
        val templates                 = reportCardEntries.filter(c => c.labwork == labwork.id && c.student != student.id)
        def slots(c: ReportCardEntry) = (c.label, c.assignmentIndex, c.date, c.start, c.end, c.room)

        destGrp.members.map(m =>
          templates.filter(_.student == m).map(_.toUniqueEntity).sortBy(_.assignmentIndex).map(slots)
        ) should contain(copies.map(slots))
        copies.map(_.id) should contain noElementsOf templates.map(_.id)
        copies.foreach { c =>
          c.entryTypes.map(t => (t.entryType, t.bool, t.int)) shouldBe (0 until 4)
            .map(i => (i.toString, None, 0))
            .toSet
        }
      }
    }

    "insert a student into an empty group as long as there are no report cards to copy" in {
      val labwork = labworks.head
      val empty   = GroupDb("empty", labwork.id, Set.empty)
      val started = GroupDb("started", labwork.id, Set(students(1).id))
      val student = students.head.id

      async(groupDap.createMany(List(empty, started)))(_ => ())
      async(dao.insertStudentToGroup(labwork.course, student, labwork.id, empty.id))(_ shouldBe 0)
      groupsOf(student, labwork.id)(_ shouldBe Seq(empty.id))

      val abandoned = GroupDb("abandoned", labwork.id, Set.empty)
      async(groupDap.create(abandoned))(_ => ())
      async(reportCardEntryDao.createMany(createReportCardEntries(List(started))))(_ => ())
      async(dao.insertStudentToGroup(labwork.course, students(2).id, labwork.id, abandoned.id).failed)(
        _.getMessage should include("no member whose report cards could be copied")
      )
      groupsOf(students(2).id, labwork.id)(_ shouldBe Seq.empty)
    }

    "fail inserting a student who still has report cards of the labwork" in {
      val labwork = labworks.head
      val groups  = createGroups
      val entries = createReportCardEntries(groups)
      val group   = groups.find(_.labwork == labwork.id).get
      val student = students.find(s => !groups.exists(_.members.contains(s.id))).get
      val left    = entries
        .find(e => group.members.contains(e.student))
        .get
        .copy(student = student.id, entryTypes = Set.empty, id = UUID.randomUUID)

      async(groupDap.createMany(groups))(_ => ())
      async(reportCardEntryDao.createMany(entries :+ left))(_ => ())

      async(dao.insertStudentToGroup(labwork.course, student.id, labwork.id, group.id).failed) {
        _.getMessage shouldBe s"student ${student.id} already has report cards in labwork ${labwork.id}"
      }
      groupsOf(student.id, labwork.id)(_ shouldBe empty)
    }

    "change only groups of the labwork and labworks of the course" in {
      val labwork = labworks.head
      val groups  = createGroups
      val group   = groups.find(_.labwork == labwork.id).get
      val foreign = groups.find(_.labwork != labwork.id).get
      val student = group.members.head

      async(groupDap.createMany(groups))(_ => ())

      async(dao.insertStudentToGroup(UUID.randomUUID, student, labwork.id, group.id).failed)(
        _ shouldBe NoEntityFound
      )
      async(dao.moveStudentToGroup(labwork.course, student, labwork.id, group.id, foreign.id).failed)(
        _.getMessage shouldBe "the groups must belong to the labwork"
      )
      groupsOf(student, labwork.id)(_ shouldBe Seq(group.id))
    }

    "replace the evaluations of a student and take the membership" in {
      val labwork = labworks.head
      val groups  = createGroups
      val group   = groups.find(_.labwork == labwork.id).get
      val student = group.members.head
      val old     = ReportCardEvaluationDb(student, labwork.id, "old", true, 0)

      async(groupDap.createMany(groups))(_ => ())
      runAsyncSequence(TableQuery[ReportCardEvaluationTable].forceInsert(old))

      async(dao.evaluateExplicit(labwork.course, student, labwork.id, group.id, ExplicitEvaluationType.Fire)) { size =>
        runAsync(
          TableQuery[ReportCardEvaluationTable].filter(e => e.user === student && e.labwork === labwork.id).result
        ) { evaluations =>
          evaluations.size shouldBe size
          evaluations.map(_.label) should not contain "old"
        }
      }
      groupsOf(student, labwork.id)(_ shouldBe empty)
    }

    "fail inserting a student into an existing group if he has already one" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      val groups  = createGroups
      val destGrp = groups.find(_.labwork == labwork.id).get
      val added   = destGrp.copy(members = destGrp.members + student.id)

      val reportCardEntries =
        createReportCardEntries(groups).filterNot(_.labwork == labwork.id)

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())
      async(reportCardEntryDao.createMany(reportCardEntries))(_ => ())
      async(groupDap.update(added))(_ => ())

      async(
        dao.insertStudentToGroup(labwork.course, student.id, labwork.id, destGrp.id).failed
      ) { error =>
        error.getMessage shouldBe s"student ${student.id} is already in group ${destGrp.id}"
      }
    }

    "remove a student from an existing group by removing application, membership and reportCardEntries" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      var groups = createGroups
      var group  = groups.find(_.labwork == labwork.id).get
      group = group.copy(members = group.members + student.id)
      groups = groups.map(g => if (g.id == group.id) group else g)

      val reportCardEntries = createReportCardEntries(groups)
      val application       = LabworkApplicationDb(labwork.id, student.id, Set.empty)

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())
      async(reportCardEntryDao.createMany(reportCardEntries))(_ => ())
      async(labworkApplicationDao.create(application))(_ => ())

      async(dao.removeStudentFromGroup(labwork.course, student.id, labwork.id, group.id))(_ shouldBe 4)

      async(labworkApplicationDao.getSingle(application.id))(
        _.isEmpty shouldBe true
      )
      groupsOf(student.id, labwork.id)(_ shouldBe empty)
      async(
        reportCardEntryDao.get(
          List(labworkFilter(labwork.id), userFilter(student.id))
        )
      )(_.isEmpty shouldBe true)
    }

    "remove a student from an existing group even if no reportCardEntries exists" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      var groups = createGroups
      var group  = groups.find(_.labwork == labwork.id).get
      group = group.copy(members = group.members + student.id)
      groups = groups.map(g => if (g.id == group.id) group else g)

      val reportCardEntries =
        createReportCardEntries(groups).filterNot(_.labwork == labwork.id)
      val application = LabworkApplicationDb(labwork.id, student.id, Set.empty)

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())
      async(reportCardEntryDao.createMany(reportCardEntries))(_ => ())
      async(labworkApplicationDao.create(application))(_ => ())

      async(dao.removeStudentFromGroup(labwork.course, student.id, labwork.id, group.id))(_ shouldBe 0)

      async(labworkApplicationDao.getSingle(application.id))(
        _.isEmpty shouldBe true
      )
      groupsOf(student.id, labwork.id)(_ shouldBe empty)
      async(
        reportCardEntryDao.get(
          List(labworkFilter(labwork.id), userFilter(student.id))
        )
      )(_.isEmpty shouldBe true)
    }

    "fail removing a student from a group if he is no member of that group" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      val groups = createGroups
      val group  = groups
        .find(g => g.labwork == labwork.id && !g.members.contains(student.id))
        .get

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())

      async(
        dao.removeStudentFromGroup(labwork.course, student.id, labwork.id, group.id).failed
      ) { error =>
        error.getMessage shouldBe s"student ${student.id} is not a member of group ${group.id}"
      }
    }

    "fail removing a student from an existing group if he has no valid application" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      var groups = createGroups
      var group  = groups.find(_.labwork == labwork.id).get
      group = group.copy(members = group.members + student.id)
      groups = groups.map(g => if (g.id == group.id) group else g)

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())

      async(
        dao.removeStudentFromGroup(labwork.course, student.id, labwork.id, group.id).failed
      ) { error =>
        error.getMessage shouldBe NoEntityFound.getMessage
      }
    }

    "fail removing a student from an existing group if he would be the last one" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      var groups = createGroups
      var group  = groups.find(_.labwork == labwork.id).get
      group = group.copy(members = Set(student.id))
      groups = groups.map(g => if (g.id == group.id) group else g)

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())

      async(
        dao.removeStudentFromGroup(labwork.course, student.id, labwork.id, group.id).failed
      ) { error =>
        error.getMessage shouldBe "there must be at least one member left after removal"
      }
    }

    "move a student into another group by changing the membership and copying reportCardEntries" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      var groups   = createGroups
      var srcGroup = groups.find(_.labwork == labwork.id).get
      srcGroup = srcGroup.copy(members = srcGroup.members + student.id)
      groups = groups.map(g => if (g.id == srcGroup.id) srcGroup else g)

      val destGroup =
        groups.find(g => g.id != srcGroup.id && g.labwork == labwork.id).get
      val reportCardEntries = createReportCardEntries(groups).map(e =>
        if (e.student == student.id && e.labwork == labwork.id)
          e.copy(entryTypes = e.entryTypes.map(_.copy(bool = Some(true))))
        else e
      )

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())
      async(reportCardEntryDao.createMany(reportCardEntries))(_ => ())

      async(
        dao.moveStudentToGroup(
          labwork.course,
          student.id,
          labwork.id,
          srcGroup.id,
          destGroup.id
        )
      )(_ shouldBe 4)
      groupsOf(student.id, labwork.id)(_ shouldBe Seq(destGroup.id))
      cardsOf(student.id, labwork.id) { moved =>
        def cards(student: UUID) =
          reportCardEntries
            .filter(c => c.student == student && c.labwork == labwork.id)
            .map(_.toUniqueEntity)
            .sortBy(_.assignmentIndex)

        val before = cards(student.id)
        moved.map(_.id) shouldBe before.map(_.id)
        moved.map(_.entryTypes) shouldBe before.map(_.entryTypes)
        destGroup.members.map(cards(_).map(c => (c.date, c.start, c.end, c.room))) should contain(
          moved.map(c => (c.date, c.start, c.end, c.room))
        )
      }
    }

    "fail moving a student into another group if src- and dest- reportCardEntries are inconsistent" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      var groups   = createGroups
      var srcGroup = groups.find(_.labwork == labwork.id).get
      srcGroup = srcGroup.copy(members = srcGroup.members + student.id)
      groups = groups.map(g => if (g.id == srcGroup.id) srcGroup else g)

      val destGroup =
        groups.find(g => g.id != srcGroup.id && g.labwork == labwork.id).get
      val reportCardEntries =
        createReportCardEntries(groups).filterNot(e => e.labwork == labwork.id && e.student == student.id)

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())
      async(reportCardEntryDao.createMany(reportCardEntries))(_ => ())

      async(
        dao
          .moveStudentToGroup(labwork.course, student.id, labwork.id, srcGroup.id, destGroup.id)
          .failed
      ) { error =>
        error.getMessage shouldBe "both src- and dest- reportCardEntries must have the same size"
      }
    }

    "fail moving a student into another group if he has no group in the first place" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      var groups   = createGroups
      var srcGroup = groups.find(_.labwork == labwork.id).get
      srcGroup = srcGroup.copy(members = srcGroup.members + student.id)
      groups = groups.map(g => if (g.id == srcGroup.id) srcGroup else g)

      val destGroup =
        groups.find(g => g.id != srcGroup.id && g.labwork == labwork.id).get
      val reportCardEntries = createReportCardEntries(groups)

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())
      async(reportCardEntryDao.createMany(reportCardEntries))(_ => ())

      async(
        dao
          .moveStudentToGroup(labwork.course, student.id, labwork.id, destGroup.id, srcGroup.id)
          .failed
      ) { error =>
        error.getMessage shouldBe s"student ${student.id} is not a member of group ${destGroup.id}"
      }
    }

    "fail moving a student into another group if he would be the last one" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      var groups   = createGroups
      var srcGroup = groups.find(_.labwork == labwork.id).get
      srcGroup = srcGroup.copy(members = Set(student.id))
      groups = groups.map(g => if (g.id == srcGroup.id) srcGroup else g)

      val destGroup =
        groups.find(g => g.id != srcGroup.id && g.labwork == labwork.id).get

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())

      async(
        dao
          .moveStudentToGroup(labwork.course, student.id, labwork.id, srcGroup.id, destGroup.id)
          .failed
      ) { error =>
        error.getMessage shouldBe "there must be at least one member left after moving"
      }
    }

    "fail moving a student into another group if reportCardEntries are not supported" in {
      val labwork = labworks.head
      val student = UserDb(
        "",
        "",
        "",
        "",
        "",
        StudentStatus,
        Some(""),
        Some(labwork.degree)
      )
      var groups   = createGroups
      var srcGroup = groups.find(_.labwork == labwork.id).get
      srcGroup = srcGroup.copy(members = srcGroup.members + student.id)
      groups = groups.map(g => if (g.id == srcGroup.id) srcGroup else g)

      val destGroup =
        groups.find(g => g.id != srcGroup.id && g.labwork == labwork.id).get
      val reportCardEntries =
        createReportCardEntries(groups).map(e => if (e.assignmentIndex == 1) e.copy(assignmentIndex = -1) else e)

      async(db.run(TableQuery[UserTable].insertOrUpdate(student)))(_ => ())
      async(groupDap.createMany(groups))(_ => ())
      async(reportCardEntryDao.createMany(reportCardEntries))(_ => ())

      async(
        dao
          .moveStudentToGroup(labwork.course, student.id, labwork.id, srcGroup.id, destGroup.id)
          .failed
      ) { error =>
        error.getMessage shouldBe "could not copy reportCardEntries because this operation is only supported on cards with a valid assignmentIndex"
      }
    }

    "merge a dropped student into the origin" in {
      def student(id: String) = UserDb(id, "", "", "", "", StudentStatus, Some(id), Some(degrees.head.id))

      // The system ids differ in case only, as they do for the same person registered twice.
      val origin       = student("merge")
      val drop         = student("MERGE")
      val friend       = student("friend")
      val role         = RoleDb("merge")
      val lab          = labworks.head.id
      val shared       = GroupDb("shared", lab, Set(origin.id, drop.id))
      val own          = GroupDb("own", labworks(1).id, Set(drop.id, friend.id))
      val dropped      = LabworkApplicationDb(lab, drop.id, Set(origin.id, friend.id))
      val invalidated  = LabworkApplicationDb(lab, drop.id, Set.empty, invalidated = Some(drop.lastModified))
      val friendOfBoth = LabworkApplicationDb(lab, friend.id, Set(origin.id, drop.id))
      val card         = createReportCardEntries(List(own)).find(_.student == drop.id).get
      val eval         = ReportCardEvaluationDb(drop.id, lab, "Testat", bool = true, 0)

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(origin, drop, friend)),
        TableQuery[RoleTable].forceInsert(role),
        TableQuery[AuthorityTable].forceInsert(AuthorityDb(drop.id, role.id)),
        groupDap.createManyQuery(List(shared, own)),
        TableQuery[LabworkApplicationTable].forceInsertAll(List(dropped, invalidated, friendOfBoth)),
        TableQuery[LabworkApplicationFriendTable].forceInsertAll(
          List(dropped, friendOfBoth).flatMap(a => a.friends.map(LabworkApplicationFriend(a.id, _)))
        ),
        reportCardEntryDao.createQuery(card),
        TableQuery[ReportCardEvaluationTable].forceInsert(eval)
      )

      async(dao.mergeUser(origin.systemId, drop.systemId))(
        _ shouldBe List(
          "mergeApps 2",
          "mergeFriends 0",
          "mergeGroups 1",
          "mergeReportCards 1",
          "mergeEvals 1",
          "deleteAuths 1",
          "deleteStudents 1"
        )
      )

      def friendsOf(app: LabworkApplicationDb) =
        TableQuery[LabworkApplicationFriendTable].filter(_.labworkApplication === app.id).map(_.user).result
      def membersOf(group: GroupDb) =
        TableQuery[GroupMembershipTable].filter(_.group === group.id).map(_.user).result

      runAsync(friendsOf(dropped))(_ shouldBe Seq(friend.id))
      runAsync(friendsOf(friendOfBoth))(_ shouldBe Seq(origin.id))
      runAsync(membersOf(shared))(_ shouldBe Seq(origin.id))
      runAsync(membersOf(own))(_ should contain theSameElementsAs Seq(origin.id, friend.id))
      runAsync(TableQuery[ReportCardEntryTable].filter(_.id === card.id).map(_.user).result)(_ shouldBe Seq(origin.id))
      runAsync(TableQuery[UserTable].filter(_.id === drop.id).exists.result)(_ shouldBe false)
    }

    "change nothing if a student can't be dropped" in {
      val origin      = UserDb("origin", "", "", "", "", StudentStatus, Some("1"), Some(degrees.head.id))
      val drop        = origin.copy(systemId = "drop", id = UUID.randomUUID)
      val role        = RoleDb("drop")
      val authority   = AuthorityDb(drop.id, role.id, Some(courses.head.id))
      val application = LabworkApplicationDb(labworks.head.id, drop.id, Set.empty)

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(origin, drop)),
        TableQuery[RoleTable].forceInsert(role),
        TableQuery[AuthorityTable].forceInsert(authority),
        TableQuery[LabworkApplicationTable].forceInsert(application)
      )

      async(dao.mergeUser(origin.systemId, drop.systemId).failed)(_.getMessage should include("related to a course"))
      async(dao.mergeUser(origin.systemId, origin.systemId).failed)(_.getMessage should include("different users"))
      runAsync(TableQuery[LabworkApplicationTable].filter(_.id === application.id).map(_.user).result)(
        _ shouldBe Seq(drop.id)
      )
    }

    "change nothing if both accounts took part in the same labwork" in {
      val origin = UserDb("both1", "", "", "", "", StudentStatus, Some("2"), Some(degrees.head.id))
      val drop   = origin.copy(systemId = "both2", id = UUID.randomUUID)
      val both   = List(origin, drop)
      val lab    = labworks.head
      val abbr   = semesters.find(_.id == lab.semester).get.abbreviation

      runAsyncSequence(TableQuery[UserTable].forceInsertAll(both))

      def refused(write: DBIO[Any], undo: DBIO[Any]): Unit = {
        runAsyncSequence(write.map(_ => ()))
        async(dao.mergeUser(origin.systemId, drop.systemId).failed)(
          _.getMessage shouldBe s"both1 and both2 both took part in ${lab.label} ($abbr)"
        )
        runAsyncSequence(undo.map(_ => ()))
      }

      val applications = both.map(u => LabworkApplicationDb(lab.id, u.id, Set.empty))
      refused(
        TableQuery[LabworkApplicationTable].forceInsertAll(applications),
        TableQuery[LabworkApplicationTable].filter(_.id.inSet(applications.map(_.id))).delete
      )
      val cards = createReportCardEntries(List(GroupDb("", lab.id, both.map(_.id).toSet)))
      refused(
        TableQuery[ReportCardEntryTable].forceInsertAll(cards),
        TableQuery[ReportCardEntryTable].filter(_.id.inSet(cards.map(_.id))).delete
      )
      val evaluations = both.map(u => ReportCardEvaluationDb(u.id, lab.id, "Testat", bool = true, 0))
      refused(
        TableQuery[ReportCardEvaluationTable].forceInsertAll(evaluations),
        TableQuery[ReportCardEvaluationTable].filter(_.id.inSet(evaluations.map(_.id))).delete
      )
      val groups = both.map(u => GroupDb(u.systemId, lab.id, Set(u.id)))
      refused(
        groupDap.createManyQuery(groups),
        groupDap.groupMembershipQuery.filter(_.group.inSet(groups.map(_.id))).delete
      )

      async(dao.mergeUser(origin.systemId, drop.systemId))(_ should contain("deleteStudents 1"))
    }

    "find students with the same or without a registration id" in {
      def student(id: String, registrationId: String) =
        UserDb(id, "", "", "", "", StudentStatus, Some(registrationId), Some(degrees.head.id))

      val duplicates  = List(student("dup1", "4711"), student("dup2", "4711"))
      val invalidated = student("dup3", "4711").copy(invalidated = Some(duplicates.head.lastModified))
      val without     = List(student("none1", "0000000000"), student("none2", "0000000000"))

      runAsyncSequence(TableQuery[UserTable].forceInsertAll(invalidated :: duplicates ++ without))

      async(dao.duplicateStudents()) { found =>
        found.keySet should not contain "0000000000"
        found("4711").map(_.id) should contain theSameElementsAs duplicates.map(_.id)
        found.values.forall(_.size > 1) shouldBe true
      }
      async(dao.usersWithoutRegistrationId()) { found =>
        found.map(_.id) should contain allElementsOf without.map(_.id)
        found.map(_.registrationId).toSet should contain noneOf ("4711", "1")
      }
    }
  }

  private def groupsOf(student: UUID, labwork: UUID)(assert: Seq[UUID] => Unit): Unit =
    runAsync(
      groupDap.groupMembershipQuery
        .filter(m => m.user === student && m.group.in(groupDap.filterValidOnly(_.labwork === labwork).map(_.id)))
        .map(_.group)
        .result
    )(assert)

  private def applicationsOf(student: UUID, labwork: UUID)(assert: Seq[LabworkApplication] => Unit): Unit =
    async(labworkApplicationDao.get(List(labworkFilter(labwork), userFilter(student)), atomic = false))(as =>
      assert(as)
    )

  private def cardsOf(student: UUID, labwork: UUID)(assert: Seq[ReportCardEntry] => Unit): Unit =
    async(reportCardEntryDao.get(List(labworkFilter(labwork), userFilter(student)), atomic = false))(cs =>
      assert(cs.sortBy(_.assignmentIndex))
    )

  private def createReportCardEntries(groups: List[GroupDb]) = {
    val reportCardEntries = for {
      g <- groups
      s <- g.members
      e <- (1 until 5).map { i =>
        val id    = UUID.randomUUID
        val types =
          (0 until 4).map(i => ReportCardEntryTypeDb(id, i.toString)).toSet

        ReportCardEntryDb(
          s,
          g.labwork,
          i.toString,
          randomLocalDate.sqlDate,
          randomLocalTime.sqlTime,
          randomLocalTime.sqlTime,
          rooms.head.id,
          types,
          i,
          id = id
        )
      }
    } yield e
    reportCardEntries
  }

  private def createGroups = {
    students
      .grouped(labworks.size)
      .grouped(labworks.size)
      .toList
      .zip(labworks)
      .zipWithIndex
      .flatMap {
        case ((ss, l), i) =>
          ss.map(s => GroupDb(UUID.randomUUID.toString, l.id, s.map(_.id).toSet))
      }
  }

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] =
    DBIO.seq(
      TableQuery[RoomTable].forceInsertAll(rooms),
      TableQuery[DegreeTable].forceInsertAll(degrees),
      TableQuery[UserTable].forceInsertAll(users),
      TableQuery[SemesterTable].forceInsertAll(semesters),
      TableQuery[CourseTable].forceInsertAll(courses),
      TableQuery[LabworkTable].forceInsertAll(labworks),
      TableQuery[LabworkApplicationTable].forceInsertAll(applications)
    )
}
