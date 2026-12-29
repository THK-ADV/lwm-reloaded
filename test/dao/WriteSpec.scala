package dao

import java.sql.Timestamp
import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.Failure
import scala.util.Success

import base.PostgresDbSpec
import dao.helper.ModelAlreadyExists
import dao.helper.NoEntityFound
import database._
import utils.date.DateTimeOps._

/** Guarantees of the operations every DAO inherits: one transaction, all or nothing, errors as if run one by one. */
final class WriteSpec extends PostgresDbSpec {

  import AbstractDaoSpec._
  import profile.api._

  private val groupDao     = app.injector.instanceOf(classOf[GroupDao])
  private val scheduleDao  = app.injector.instanceOf(classOf[ScheduleEntryDao])
  private val lappDao      = app.injector.instanceOf(classOf[LabworkApplicationDao])
  private val blacklistDao = app.injector.instanceOf(classOf[BlacklistDao])
  private val degreeDao    = app.injector.instanceOf(classOf[DegreeDao])

  private val lab     = labworks.head
  private val longAgo = Timestamp.valueOf("2020-01-01 00:00:00")

  private val card = ReportCardEntryDb(
    students.head.id,
    lab.id,
    "card",
    LocalDate.of(2026, 10, 1).sqlDate,
    LocalTime.of(8, 0).sqlTime,
    LocalTime.of(9, 0).sqlTime,
    rooms.head.id,
    0
  )

  private val insertCard =
    DBIO.seq(ReportCards.cards += card, ReportCards.types += ReportCardEntryTypeDb(card.id, "Testat"))

  private def group(label: String, members: UserDb*) = GroupDb(label, lab.id, members.map(_.id).toSet)

  private def storedGroups = groupDao.get(atomic = false).map(_.toSet)

  private def memberships =
    groupDao.db.run(groupDao.groupMembershipQuery.result).map(_.map(m => (m.group, m.student)).sortBy(_.toString))

  protected override def dependencies =
    DBIO.seq(
      TableQuery[DegreeTable] ++= degrees,
      TableQuery[UserTable] ++= employees ++ students,
      TableQuery[SemesterTable] ++= semesters,
      TableQuery[CourseTable] ++= courses,
      TableQuery[LabworkTable] ++= labworks,
      TableQuery[RoomTable] ++= rooms
    )

  protected override def beforeEach(): Unit = {
    super.beforeEach()
    runAsyncSequence(
      scheduleDao.scheduleEntrySupervisorQuery.delete,
      scheduleDao.tableQuery.delete,
      groupDao.groupMembershipQuery.delete,
      groupDao.tableQuery.delete,
      ReportCards.cards.delete,
      TableQuery[ReportCardEvaluationTable].delete,
      lappDao.lappFriendQuery.delete,
      lappDao.tableQuery.delete,
      blacklistDao.tableQuery.delete
    )
  }

  "Concurrent writes" should {
    "check both accounts for conflicts after the pending application commits" in {
      val origin   = students.head.copy(campusId = "origin", id = UUID.randomUUID)
      val drop     = students.head.copy(campusId = "drop", id = UUID.randomUUID)
      val service  = app.injector.instanceOf(classOf[LwmServiceDao])
      val existing = LabworkApplicationDb(lab.id, drop.id, Set.empty)
      val pending  = LabworkApplicationDb(lab.id, origin.id, Set.empty)
      runAsyncSequence(TableQuery[UserTable].forceInsertAll(List(origin, drop)), lappDao.createQuery(existing))

      val merged = afterLock(LabworkScope.lock(lab.course, lab.id).andThen(lappDao.createQuery(pending))) {
        service.mergeUser(origin.id, drop.id)
      }
      async(merged.failed)(_.getMessage should include("both took part"))
      async(lappDao.preferences(lab.id))(_.map(_._1).toSet shouldBe Set(origin.id, drop.id))
    }

    "reject a reset that waited behind a committed evaluation" in {
      val result = ReportCardEvaluationDb(students.head.id, lab.id, passed = true)
      runAsyncSequence(insertCard)
      val pending = LabworkScope.lock(lab.course, lab.id).andThen(TableQuery[ReportCardEvaluationTable] += result)
      async(afterLock(pending)(scheduleDao.deleteSchedule(lab.course, lab.id, true)).failed)(
        _.getMessage should include("Prüfungsergebnisse")
      )
      runAsync(ReportCards.cards.length.result)(_ shouldBe 1)
    }

    "include cards appended just before deletion" in {
      val appended = LabworkScope.lock(lab.course, lab.id).andThen(insertCard)
      async(afterLock(appended)(scheduleDao.deleteSchedule(lab.course, lab.id, true)))(_ shouldBe 0)
      runAsync(ReportCards.cards.length.result)(_ shouldBe 0)
      runAsync(ReportCards.types.length.result)(_ shouldBe 0)
    }

    "retain the applicant check when another transaction changes ownership" in {
      val app = LabworkApplicationDb(lab.id, students.head.id, Set.empty)
      runAsyncSequence(lappDao.createQuery(app))
      val row      = lappDao.rows.filter(_.id === app.id)
      val transfer = row.map(_.user).update(students(1).id)
      val removed  = afterLock(transfer) {
        lappDao.transaction(lappDao.deleteSingleQuery(row.filter(_.user === app.applicant)))
      }
      async(removed.failed)(_ shouldBe NoEntityFound)
      runAsync(row.map(_.user).result)(_ shouldBe Seq(students(1).id))
    }
  }

  "Creating many entities" should {

    "store them with their related rows" in {
      val groups = List(group("a", students.head), group("b", students(1), students(2)), group("c"))

      async(groupDao.createMany(groups))(_ shouldBe groups)
      async(storedGroups)(_ shouldBe groups.map(_.toUniqueEntity).toSet)
    }

    "create nothing if one of them exists" in {
      val existing = group("b", students.head)
      val repeated = group("b", students(1))

      async(groupDao.create(existing))(_ shouldBe existing)
      async(groupDao.createMany(List(group("a", students(2)), repeated, group("c"))).failed) {
        _ shouldBe ModelAlreadyExists(repeated, Seq(existing.copy(members = Set.empty)))
      }
      async(memberships)(_ shouldBe Seq((existing.id, students.head.id)))
      async(storedGroups)(_ shouldBe Set(existing.toUniqueEntity))
    }

    "create nothing if one repeats an earlier one" in {
      val first  = group("a", students.head)
      val second = group("a", students(1))

      async(groupDao.createMany(List(group("b"), first, second)).failed) {
        _ shouldBe ModelAlreadyExists(second, Seq(first.copy(members = Set.empty)))
      }
      async(storedGroups)(_ shouldBe empty)
    }

    "ignore deleted entities" in {
      val (before, after) = (group("a"), group("a"))

      async(for {
        _ <- groupDao.create(before)
        _ <- groupDao.delete(before.id)
        _ <- groupDao.createMany(List(after))
        s <- storedGroups
      } yield s)(_ shouldBe Set(after.toUniqueEntity))
    }

    "respect the order if the rule is not symmetric" in {
      val day    = LocalDate.of(2026, 10, 1)
      val global = BlacklistDb.entireDay("global", day, global = true)
      val local  = BlacklistDb.entireDay("local", day, global = false)

      async(blacklistDao.createMany(List(global, local)).failed)(_ shouldBe ModelAlreadyExists(local, Seq(global)))
      async(blacklistDao.createMany(List(local, global)))(_ shouldBe List(local, global))
    }

    "create nothing if one violates a business rule" in {
      def application(applicant: UserDb, friend: UserDb) = LabworkApplicationDb(lab.id, applicant.id, Set(friend.id))

      async(
        lappDao
          .createMany(List(application(students.head, students(1)), application(students(1), students(1))))
          .failed
      )(_.getMessage should include("can't be an applicant and friend"))
      runAsync(lappDao.rows.length.result)(_ shouldBe 0)
    }
  }

  "Creating many entities partially" should {
    "report each entity and keep the others" in {
      def day(i: Int)            = BlacklistDb.entireDay(s"$i", LocalDate.of(2026, 10, i), global = true)
      val (stored, first, again) = (day(1), day(2), day(2))
      val (exists, last)         = (day(1), day(3))

      async(blacklistDao.create(stored))(_ shouldBe stored)
      async(blacklistDao.createManyPartial(List(first, exists, again, last))) {
        _ shouldBe List(
          Success(first),
          Failure(ModelAlreadyExists(exists, Seq(stored))),
          Failure(ModelAlreadyExists(again, Seq(first))),
          Success(last)
        )
      }
      async(blacklistDao.get())(_.map(_.id) should contain theSameElementsAs List(stored, first, last).map(_.id))
    }

    "create nothing if the database rejects one of them" in {
      val groups = List(group("a"), group("b").copy(labwork = UUID.randomUUID), group("c"))

      async(groupDao.createManyPartial(groups).failed)(_ shouldBe a[java.sql.SQLException])
      async(groupDao.get())(_ shouldBe empty)
    }
  }

  "Deleting an entity" should {
    "return it as it was, and remove its related rows" in {
      val (a, b) = (group("a", students.head), group("b", students(1)))

      async(for {
        _       <- groupDao.createMany(List(a, b))
        removed <- groupDao.delete(a.id)
        again   <- groupDao.delete(a.id).failed
        left    <- memberships
      } yield (removed, again, left))(
        _ shouldBe (a.copy(members = Set.empty), NoEntityFound, Seq((b.id, students(1).id)))
      )
    }
  }

  "Updating an entity" should {

    "replace its related rows and set the time of modification" in {
      val g       = group("a", students.head)
      val updated = g.copy(lastModified = longAgo, members = Set(students(1).id, students(2).id))

      async(for {
        _       <- groupDao.create(g)
        result  <- groupDao.update(updated)
        members <- memberships
        stored  <- groupDao.db.run(groupDao.tableQuery.filter(_.lastModified === longAgo).exists.result)
      } yield (result, members, stored))(
        _ shouldBe (updated, updated.members.toSeq.map((g.id, _)).sortBy(_.toString), true)
      )
    }

    "change nothing if it is unknown, invalid or gets another key" in {
      val (a, b) = (group("a", students.head), group("b", students(1)))

      async(for {
        _ <- groupDao.createMany(List(a, b))
        _ <- groupDao.delete(b.id)
      } yield ())(_ => ())

      val otherKey = a.copy(label = "c", members = Set.empty)
      List(
        group("x")                  -> NoEntityFound,
        b.copy(members = Set.empty) -> NoEntityFound,
        otherKey                    -> ModelAlreadyExists(otherKey, a.copy(members = Set.empty))
      ).foreach {
        case (wrong, error) =>
          async(groupDao.update(wrong).failed)(_ shouldBe error)
          async(memberships)(_ shouldBe Seq((a.id, students.head.id)))
          async(groupDao.get(atomic = false))(_ shouldBe Seq(a.toUniqueEntity))
      }
    }
  }

  "Combining two writes" should {
    "undo the first if the second fails" in {
      val degree = DegreeDb("label", "combined")

      async(for {
        _       <- degreeDao.transaction(degreeDao.createQuery(degree).zip(DBIO.failed(NoEntityFound))).failed
        degrees <- degreeDao.get(List(_.id === degree.id))
      } yield degrees)(_ shouldBe empty)
    }
  }

  "Reading a single entity" should {
    "not be distracted by a deleted one" in {
      val old     = DegreeDb("old", "unique")
      val current = DegreeDb("current", "unique")

      async(for {
        _      <- degreeDao.db.run(degreeDao.tableQuery ++= List(old, current))
        _      <- degreeDao.delete(old.id)
        degree <- degreeDao.filter(_.abbreviation === "unique")
      } yield degree)(_ shouldBe Seq(current.toUniqueEntity))
    }
  }
}
