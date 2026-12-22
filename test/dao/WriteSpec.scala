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
import dao.helper.TableFilter.labworkFilter
import database._
import utils.date.DateTimeOps._

/** Guarantees of the operations every DAO inherits: one transaction, all or nothing, errors as if run one by one. */
final class WriteSpec extends PostgresDbSpec {

  import AbstractDaoSpec._
  import profile.api._

  private val cardDao       = app.injector.instanceOf(classOf[ReportCardEntryDao])
  private val groupDao      = app.injector.instanceOf(classOf[GroupDao])
  private val scheduleDao   = app.injector.instanceOf(classOf[ScheduleEntryDao])
  private val lappDao       = app.injector.instanceOf(classOf[LabworkApplicationDao])
  private val evaluationDao = app.injector.instanceOf(classOf[ReportCardEvaluationDao])
  private val blacklistDao  = app.injector.instanceOf(classOf[BlacklistDao])
  private val degreeDao     = app.injector.instanceOf(classOf[DegreeDao])

  private val lab     = labworks.head
  private val longAgo = Timestamp.valueOf("2020-01-01 00:00:00")

  private def card(index: Int, student: UserDb = students.head) = {
    val id = UUID.randomUUID
    ReportCardEntryDb(
      student.id,
      lab.id,
      s"card $index",
      LocalDate.of(2026, 10, 1).sqlDate,
      LocalTime.of(8, 0).sqlTime,
      LocalTime.of(9, 0).sqlTime,
      rooms.head.id,
      Set(ReportCardEntryTypeDb(id, "Testat"), ReportCardEntryTypeDb(id, "Bonus")),
      index,
      lastModified = longAgo,
      id = id
    )
  }

  private def group(label: String, members: UserDb*) = GroupDb(label, lab.id, members.map(_.id).toSet)

  private def storedCards =
    cardDao.db.run(cardDao.withEntryTypes(cardDao.filterBy(List(labworkFilter(lab.id))))).map(_.toSet)

  private def numberOfTypes = cardDao.db.run(cardDao.entryTypeQuery.length.result)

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
      cardDao.entryTypeQuery.delete,
      cardDao.tableQuery.delete,
      evaluationDao.tableQuery.delete,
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
      val result = ReportCardEvaluationDb(students.head.id, lab.id, "Testat", true, 1)
      runAsyncSequence(cardDao.createQuery(card(0)))
      val pending = LabworkScope.lock(lab.course, lab.id).andThen(evaluationDao.tableQuery += result)
      async(afterLock(pending)(scheduleDao.deleteSchedule(lab.course, lab.id, true)).failed)(
        _.getMessage should include("Prüfungsergebnisse")
      )
      async(storedCards)(_.size shouldBe 1)
    }

    "include cards appended just before deletion" in {
      val appended = LabworkScope.lock(lab.course, lab.id).andThen(cardDao.createQuery(card(1)))
      async(afterLock(appended)(scheduleDao.deleteSchedule(lab.course, lab.id, true)))(_ shouldBe 0)
      async(storedCards)(_ shouldBe empty)
      async(numberOfTypes)(_ shouldBe 0)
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
      val cards = List(card(0), card(1), card(0, students(1)))

      async(cardDao.createMany(cards))(_ shouldBe cards)
      async(storedCards)(_ shouldBe cards.toSet)
    }

    "create nothing if one of them exists" in {
      val existing = card(1)
      val repeated = card(1)

      async(cardDao.create(existing))(_ shouldBe existing)
      async(cardDao.createMany(List(card(0), repeated, card(2))).failed) {
        _ shouldBe ModelAlreadyExists(repeated, Seq(existing.copy(entryTypes = Set.empty)))
      }
      async(storedCards)(_ shouldBe Set(existing))
      async(numberOfTypes)(_ shouldBe 2)
    }

    "create nothing if one repeats an earlier one" in {
      val first  = card(0)
      val second = card(0)

      async(cardDao.createMany(List(card(1), first, second)).failed) {
        _ shouldBe ModelAlreadyExists(second, Seq(first.copy(entryTypes = Set.empty)))
      }
      async(storedCards)(_ shouldBe empty)
    }

    "ignore deleted entities" in {
      val (before, after) = (card(0), card(0))

      async(for {
        _ <- cardDao.create(before)
        _ <- cardDao.delete(before.id)
        _ <- cardDao.createMany(List(after))
        s <- storedCards
      } yield s)(_ shouldBe Set(after))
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
      async(lappDao.get())(_ shouldBe empty)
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
      val cards = List(card(0), card(1))

      async(for {
        _       <- cardDao.createMany(cards)
        removed <- cardDao.delete(cards.head.id)
        again   <- cardDao.delete(cards.head.id).failed
        left    <- storedCards
        types   <- numberOfTypes
      } yield (removed, again, left, types))(
        _ shouldBe (cards.head.copy(entryTypes = Set.empty), NoEntityFound, Set(cards(1)), 2)
      )
    }
  }

  "Updating an entity" should {

    "replace its related rows and set the time of modification" in {
      val g       = group("a", students.head).copy(lastModified = longAgo)
      val updated = g.copy(members = Set(students(1).id, students(2).id))

      async(for {
        _       <- groupDao.create(g)
        result  <- groupDao.update(updated)
        members <- memberships
        stale   <- groupDao.db.run(groupDao.tableQuery.filter(_.lastModified === longAgo).exists.result)
      } yield (result, members, stale))(
        _ shouldBe (updated, updated.members.toSeq.map((g.id, _)).sortBy(_.toString), false)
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
        _       <- degreeDao.zip(degreeDao.createQuery(degree), DBIO.failed(NoEntityFound)).failed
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
        degree <- degreeDao.getSingleWhere(_.abbreviation === "unique")
      } yield degree)(_.value shouldBe current.toUniqueEntity)
    }
  }
}
