package dao

import java.util.UUID

import base.PostgresDbSpec
import controllers.serviceResource.ExplicitEvaluationType
import dao.helper.NoEntityFound
import database._

final class LwmServiceDaoSpec extends PostgresDbSpec {

  import AbstractDaoSpec._
  import profile.api._

  private val dao = app.injector.instanceOf(classOf[LwmServiceDao])
  app.injector.instanceOf(classOf[GroupDao])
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
}
