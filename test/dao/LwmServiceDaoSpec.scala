package dao

import java.util.UUID

import base.PostgresDbSpec
import controllers.serviceResource.ExplicitEvaluationType
import dao.helper.NoEntityFound
import database._
import database.helper.UserStatus.StudentStatus

final class LwmServiceDaoSpec extends PostgresDbSpec {
  import scala.concurrent.ExecutionContext.Implicits.global

  import AbstractDaoSpec._
  import profile.api._

  private val dao         = app.injector.instanceOf(classOf[LwmServiceDao])
  private val groupDao    = app.injector.instanceOf(classOf[GroupDao])
  private val members     = TableQuery[GroupMembershipTable]
  private val cards       = TableQuery[ReportCardEntryTable]
  private val types       = TableQuery[ReportCardEntryTypeTable]
  private val evaluations = TableQuery[ReportCardEvaluationTable]

  private val List(lab, otherLab)                   = labworks.take(2): @unchecked
  private val List(single, first, second, newcomer) = students.take(4): @unchecked

  private val groupA  = GroupDb("A", lab.id, Set(single.id))
  private val groupB  = GroupDb("B", lab.id, Set(first.id, second.id))
  private val foreign = GroupDb("foreign", otherLab.id, Set(newcomer.id))

  protected override def dependencies = labworkData()

  protected override def beforeEach(): Unit = {
    super.beforeEach()
    runAsyncSequence(
      resetLabworks(),
      TableQuery[GroupTable] ++= List(groupA, groupB, foreign),
      members ++= List(groupA, groupB, foreign).flatMap(g => g.members.map(GroupMembership(g.id, _)))
    )
  }

  /** Two cards with a mark each. The slots of different days have nothing in common. */
  private def insertCards(student: UserDb, day: Int, indices: List[Int] = List(0, 1)): List[ReportCardEntryDb] = {
    val rows = indices.map(i =>
      cardOf(student, lab, i, java.time.LocalDate.of(2026, 10, day).plusWeeks(i), hour = day).copy(room = rooms(day).id)
    )
    runAsyncSequence(cards ++= rows, types ++= rows.map(c => ReportCardEntryTypeDb(c.id, "Testat", Some(true), day)))
    rows
  }

  private def insertApplication(student: UserDb) =
    runAsyncSequence(TableQuery[LabworkApplicationTable] += LabworkApplicationDb(lab.id, student.id, Set.empty))

  private def insert(student: UserDb, group: GroupDb, course: UUID = lab.course) =
    dao.insertStudentToGroup(course, student.id, lab.id, group.id)

  private def remove(student: UserDb, group: GroupDb) =
    dao.removeStudentFromGroup(lab.course, student.id, lab.id, group.id)

  private def move(student: UserDb, from: GroupDb, to: GroupDb) =
    dao.moveStudentToGroup(lab.course, student.id, lab.id, from.id, to.id)

  /** The groups of the student in this labwork and the number of applications. */
  private def participation(student: UserDb)(expectedGroups: GroupDb*)(applications: Int): Unit = {
    runAsync(members.filter(m => m.user === student.id && m.group =!= foreign.id).map(_.group).result)(
      _ shouldBe expectedGroups.map(_.id)
    )
    runAsync(TableQuery[LabworkApplicationTable].filter(_.user === student.id).map(_.labwork).result)(
      _ shouldBe Seq.fill(applications)(lab.id)
    )
  }

  private def slot(c: ReportCardEntryDb) = (c.label, c.assignmentIndex, c.date, c.start, c.end, c.room)

  private def cardsOf(student: UserDb): Seq[ReportCardEntryDb] =
    db.run(cards.filter(_.user === student.id).sortBy(_.assignmentIndex).result).futureValue

  private def marksOf(rows: Seq[ReportCardEntryDb]): Seq[(String, Option[Boolean], Int)] =
    db.run(types.filter(_.reportCardEntry.inSet(rows.map(_.id))).result)
      .futureValue
      .map(t => (t.entryType, t.bool, t.int))

  "A student" should {

    "be inserted into a group with one application, whether it exists or not" in {
      val application = LabworkApplicationDb(lab.id, newcomer.id, Set(first.id))
      val stored      = TableQuery[LabworkApplicationTable].filter(_.user === newcomer.id)
      runAsyncSequence(
        TableQuery[LabworkApplicationTable] += application,
        TableQuery[LabworkApplicationFriendTable] += LabworkApplicationFriend(application.id, first.id)
      )
      async(insert(newcomer, groupA))(_ shouldBe 0)
      participation(newcomer)(groupA)(applications = 1)
      runAsync(stored.map(a => (a.id, a.lastModified)).result)(
        _ shouldBe Seq((application.id, application.lastModified))
      )
      runAsync(TableQuery[LabworkApplicationFriendTable].map(f => (f.labworkApplication, f.user)).result)(
        _ shouldBe Seq((application.id, first.id))
      )
      async(dao.insertStudentToGroup(otherLab.course, first.id, otherLab.id, foreign.id))(_ shouldBe 0)
      runAsync(TableQuery[LabworkApplicationTable].filter(_.user === first.id).map(_.labwork).result)(
        _ shouldBe Seq(otherLab.id)
      )
    }

    "be inserted with the cards of a member, but without the marks" in {
      val templates = insertCards(single, day = 1)
      async(insert(newcomer, groupA))(_ shouldBe 2)
      participation(newcomer)(groupA)(applications = 1)
      val copies = cardsOf(newcomer)
      copies.map(slot) shouldBe templates.map(slot)
      copies.map(_.id) should contain noElementsOf templates.map(_.id)
      marksOf(copies) shouldBe Seq.fill(2)(("Testat", None, 0))
    }

    "be inserted into an empty group as long as there are no report cards to copy" in {
      val List(empty, abandoned) = List("C", "D").map(GroupDb(_, lab.id, Set.empty)): @unchecked
      runAsyncSequence(TableQuery[GroupTable] ++= List(empty, abandoned))
      async(insert(newcomer, empty))(_ shouldBe 0)
      insertCards(single, day = 1)
      failing("no member whose report cards could be copied")(insert(students(4), abandoned))
      participation(students(4))()(applications = 0)
    }

    "not be inserted twice, with leftover cards or from another course" in {
      failing(s"student ${first.id} is already in group ${groupB.id}")(insert(first, groupB))
      failing(NoEntityFound.getMessage)(insert(newcomer, groupA, course = UUID.randomUUID))
      List(single, newcomer).foreach(insertCards(_, day = 1))
      failing(s"student ${newcomer.id} already has report cards in labwork ${lab.id}")(insert(newcomer, groupA))
      participation(newcomer)()(applications = 0)
    }

    "be removed with application, membership and report cards, unless there is a result" in {
      List(first, second).foreach(insertCards(_, day = 1))
      insertApplication(first)
      runAsyncSequence(evaluations += ReportCardEvaluationDb(first.id, lab.id, passed = true))
      failing("Prüfungsergebnisse")(remove(first, groupB))
      participation(first)(groupB)(applications = 1)
      runAsyncSequence(evaluations.delete)
      async(remove(first, groupB))(_ shouldBe 2)
      participation(first)()(applications = 0)
      cardsOf(first) shouldBe empty
      cardsOf(second) should have size 2
    }

    "be removed even if the application was deleted before" in {
      async(remove(first, groupB))(_ shouldBe 0)
      participation(first)()(applications = 0)
    }

    "not be removed as the last member or without membership" in {
      failing("there must be at least one member left after removal")(remove(single, groupA))
      failing(s"student ${newcomer.id} is not a member of group ${groupB.id}")(remove(newcomer, groupB))
    }

    "be moved with marks to the appointments of the other group" in {
      val before = insertCards(first, day = 1)
      val target = insertCards(single, day = 2)
      async(move(first, groupB, groupA))(_ shouldBe 2)
      participation(first)(groupA)(applications = 0)
      val moved = cardsOf(first)
      moved.map(_.id) shouldBe before.map(_.id)
      moved.map(slot) shouldBe target.map(slot)
      marksOf(moved) shouldBe Seq.fill(2)(("Testat", Some(true), 1))
    }

    "not be moved as the last member, without membership or to another labwork" in {
      failing("there must be at least one member left after moving")(move(single, groupA, groupB))
      failing(s"student ${newcomer.id} is not a member of group ${groupB.id}")(move(newcomer, groupB, groupA))
      failing("the groups must belong to the labwork")(move(first, groupB, foreign))
      participation(first)(groupB)(applications = 0)
    }

    "not be moved if the cards do not match or have no valid index" in {
      insertCards(single, day = 2)
      insertCards(first, day = 1, indices = List(0))
      failing("must have the same size")(move(first, groupB, groupA))
      insertCards(first, day = 1, indices = List(-1))
      failing("only supported on cards with a valid assignmentIndex")(move(first, groupB, groupA))
      participation(first)(groupB)(applications = 0)
    }

    "lose the membership with an explicit decision" in {
      runAsyncSequence(evaluations += ReportCardEvaluationDb(first.id, lab.id, passed = true))
      async(dao.evaluateExplicit(lab.course, first.id, lab.id, groupB.id, ExplicitEvaluationType.Fire))(_ shouldBe 1)
      runAsync(evaluations.map(e => (e.user, e.passed, e.explicit)).result)(_ shouldBe Seq((first.id, false, true)))
      participation(first)()(applications = 0)
    }
  }

  "The consolidation of accounts" should {

    "merge a dropped student into the origin" in {
      def student(id: String) = UserDb(id, "", "", "", StudentStatus, Some(id), Some(degrees.head.id))

      // An unlinked account can only be selected by its UUID.
      val origin       = student("merge")
      val drop         = student("MERGE").copy(campusId = UserDb.MissingCampusId)
      val friend       = student("friend")
      val role         = RoleDb(security.LWMRole.StudentRole.label)
      val lab          = labworks.head.id
      val shared       = GroupDb("shared", lab, Set(origin.id, drop.id))
      val own          = GroupDb("own", labworks(1).id, Set(drop.id, friend.id))
      val dropped      = LabworkApplicationDb(lab, drop.id, Set(origin.id, friend.id))
      val friendOfBoth = LabworkApplicationDb(lab, friend.id, Set(origin.id, drop.id))
      val card         = cardOf(drop, labworks(1))
      val passedOn     = java.sql.Timestamp.valueOf("2020-01-01 12:30:00")
      val eval         = ReportCardEvaluationDb(drop.id, lab, passed = true, explicit = true, passedOn)

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(origin, drop, friend)),
        TableQuery[RoleTable].forceInsert(role),
        TableQuery[AuthorityTable].forceInsert(AuthorityDb(drop.id, role.id)),
        DBIO.sequence(List(shared, own).map(groupDao.createQuery)),
        TableQuery[LabworkApplicationTable].forceInsertAll(List(dropped, friendOfBoth)),
        TableQuery[LabworkApplicationFriendTable].forceInsertAll(
          List(dropped, friendOfBoth).flatMap(a => a.friends.map(LabworkApplicationFriend(a.id, _)))
        ),
        cards += card,
        TableQuery[ReportCardEvaluationTable].forceInsert(eval)
      )

      async(dao.mergeUser(drop.id, origin.id).failed)(_.getMessage should include("must have a CampusID"))
      async(dao.mergeUser(origin.id, drop.id))(
        _ shouldBe List(
          "mergeApps 1",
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
      runAsync(TableQuery[ReportCardEvaluationTable].filter(_.user === origin.id).result)(
        _ shouldBe Seq(eval.copy(student = origin.id))
      )
      runAsync(TableQuery[UserTable].filter(_.id === drop.id).exists.result)(_ shouldBe false)
    }

    "preserve a global administrator on the dropped account and refuse the merge" in {
      val admin = employees.head.copy(id = UUID.randomUUID, campusId = UserDb.MissingCampusId)
      val role  = RoleDb(security.LWMRole.Admin.label)
      val grant = AuthorityDb(admin.id, role.id)
      runAsyncSequence(
        TableQuery[UserTable].forceInsert(admin),
        TableQuery[RoleTable].forceInsert(role),
        TableQuery[AuthorityTable].forceInsert(grant)
      )
      async(dao.mergeUser(students.head.id, admin.id).failed)(_.getMessage should include("privileged access"))
      runAsync(TableQuery[AuthorityTable].filter(_.id === grant.id).exists.result)(_ shouldBe true)
    }

    "change nothing if a student can't be dropped" in {
      val origin      = UserDb("origin", "", "", "", StudentStatus, Some("1"), Some(degrees.head.id))
      val drop        = origin.copy(campusId = "drop", id = UUID.randomUUID)
      val role        = RoleDb("drop")
      val authority   = AuthorityDb(drop.id, role.id, Some(courses.head.id))
      val application = LabworkApplicationDb(labworks.head.id, drop.id, Set.empty)

      runAsyncSequence(
        TableQuery[UserTable].forceInsertAll(List(origin, drop)),
        TableQuery[RoleTable].forceInsert(role),
        TableQuery[AuthorityTable].forceInsert(authority),
        TableQuery[LabworkApplicationTable].forceInsert(application)
      )

      async(dao.mergeUser(origin.id, drop.id).failed)(_.getMessage should include("related to a course"))
      async(dao.mergeUser(origin.id, origin.id).failed)(_.getMessage should include("different users"))
      runAsync(TableQuery[LabworkApplicationTable].filter(_.id === application.id).map(_.user).result)(
        _ shouldBe Seq(drop.id)
      )
    }

    "change nothing if both accounts took part in the same labwork" in {
      val origin = UserDb("both1", "", "", "", StudentStatus, Some("2"), Some(degrees.head.id))
      val drop   = origin.copy(campusId = "both2", id = UUID.randomUUID)
      val both   = List(origin, drop)
      val lab    = labworks.head
      val abbr   = semesters.find(_.id == lab.semester).get.abbreviation

      runAsyncSequence(TableQuery[UserTable].forceInsertAll(both))

      def refused(write: DBIO[Any], undo: DBIO[Any]): Unit = {
        runAsyncSequence(write.map(_ => ()))
        async(dao.mergeUser(origin.id, drop.id).failed)(
          _.getMessage shouldBe s"${origin.id} and ${drop.id} both took part in ${lab.label} ($abbr)"
        )
        runAsyncSequence(undo.map(_ => ()))
      }

      val applications = both.map(u => LabworkApplicationDb(lab.id, u.id, Set.empty))
      refused(
        TableQuery[LabworkApplicationTable].forceInsertAll(applications),
        TableQuery[LabworkApplicationTable].filter(_.id.inSet(applications.map(_.id))).delete
      )
      val cards = both.map(cardOf(_, lab))
      refused(
        TableQuery[ReportCardEntryTable].forceInsertAll(cards),
        TableQuery[ReportCardEntryTable].filter(_.id.inSet(cards.map(_.id))).delete
      )
      val evaluations = both.map(u => ReportCardEvaluationDb(u.id, lab.id, passed = true))
      refused(
        TableQuery[ReportCardEvaluationTable].forceInsertAll(evaluations),
        TableQuery[ReportCardEvaluationTable].filter(_.user.inSet(both.map(_.id))).delete
      )
      val groups = both.map(u => GroupDb(u.campusId, lab.id, Set(u.id)))
      refused(
        DBIO.sequence(groups.map(groupDao.createQuery)),
        groupDao.groupMembershipQuery.filter(_.group.inSet(groups.map(_.id))).delete
      )

      async(dao.mergeUser(origin.id, drop.id))(_ should contain("deleteStudents 1"))
    }

    "find students with the same or without a registration id" in {
      def student(id: String, registrationId: String) =
        UserDb(id, "", "", "", StudentStatus, Some(registrationId), Some(degrees.head.id))

      val duplicates = List(student("dup1", "4711"), student("dup2", "4711"))
      val inactive   = student("dup3", "4711").copy(disabledAt = Some(duplicates.head.lastModified))
      val without    = List(student("none1", "0000000000"), student("none2", "0000000000"))

      runAsyncSequence(TableQuery[UserTable].forceInsertAll(inactive :: duplicates ++ without))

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
}
