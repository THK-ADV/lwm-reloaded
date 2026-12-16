package dao

import java.sql.Timestamp
import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.util.Failure
import scala.util.Success

import base.PostgresDbSpec
import dao.helper.ModelAlreadyExists
import dao.helper.NoEntityFound
import dao.helper.TableFilter.labworkFilter
import database._
import utils.date.DateTimeOps._

/** Guarantees of the operations every DAO inherits: one transaction, all or nothing, errors as if run one by one. */
final class BulkWriteSpec extends PostgresDbSpec {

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

  private def storedCards = cardDao.db.run(cardDao.withEntryTypes(List(labworkFilter(lab.id)))).map(_.toSet)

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

      // the DAOs without an own key lookup
      val (a, b) = (group("a"), group("A"))
      async(groupDao.createMany(List(a, b)).failed)(_ shouldBe ModelAlreadyExists(b, Seq(a)))
      async(groupDao.get())(_ shouldBe empty)
    }

    "report a known id like any other existing entity" in {
      val g     = group("a")
      val entry = ScheduleEntryDb(
        lab.id,
        LocalTime.of(8, 0).sqlTime,
        LocalTime.of(9, 0).sqlTime,
        LocalDate.of(2026, 10, 1).sqlDate,
        rooms.head.id,
        Set.empty,
        g.id
      )

      async(for {
        _ <- groupDao.create(g)
        _ <- scheduleDao.create(entry)
        e <- scheduleDao.createMany(List(entry.copy(id = UUID.randomUUID), entry)).failed
      } yield e)(_ shouldBe ModelAlreadyExists(entry, Seq(entry)))
      async(scheduleDao.createMany(List.fill(2)(entry.copy(id = UUID(0, 1)))).failed)(
        _ shouldBe a[ModelAlreadyExists[?]]
      )
      async(scheduleDao.get(atomic = false))(_.map(_.id) shouldBe Seq(entry.id))
    }

    "ignore invalidated entities" in {
      val (before, after) = (card(0), card(0))

      async(for {
        _ <- cardDao.create(before)
        _ <- cardDao.invalidate(before.id)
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

    "let only one of two simultaneous requests succeed" in {
      def request = cardDao.createMany((0 until 200).map(card(_)).toList).transform(Success(_))

      async(Future.sequence(List(request, request))) { results =>
        results.count(_.isSuccess) shouldBe 1
        results.collect { case Failure(e) => e }.head shouldBe a[ModelAlreadyExists[?]]
      }
      async(storedCards)(_ should have size 200)
    }

    "handle more values than a statement may have parameters" in {
      val cards = (0 until 7000).map(card(_)).toList // 11 columns each

      async(
        for {
          created     <- cardDao.createMany(cards)
          updated     <- cardDao.updateMany(cards.map(_.copy(label = "updated")))
          invalidated <- cardDao.invalidateMany(cards.map(_.id))
          remaining   <- storedCards
          types       <- numberOfTypes
        } yield (created.size, updated.size, invalidated.size, remaining.size, types)
      )(_ shouldBe (7000, 7000, 7000, 0, 0))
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
  }

  "Invalidating many entities" should {

    "return them in the given order as they were, and remove their related rows" in {
      val cards = List(card(0), card(1), card(2))

      async(for {
        _       <- cardDao.createMany(cards)
        removed <- cardDao.invalidateMany(List(cards(2).id, cards.head.id))
        left    <- storedCards
        types   <- numberOfTypes
      } yield (removed, left, types)) {
        case (removed, left, types) =>
          removed shouldBe List(cards(2), cards.head).map(_.copy(entryTypes = Set.empty))
          removed.map(c => (c.lastModified, c.invalidated)).distinct shouldBe List((longAgo, None))
          left shouldBe Set(cards(1))
          types shouldBe 2
      }
    }

    "change nothing if an id is unknown, invalid or repeated" in {
      val cards   = List(card(0), card(1))
      val invalid = card(2)

      async(for {
        _ <- cardDao.createMany(invalid :: cards)
        _ <- cardDao.invalidate(invalid.id)
      } yield ())(_ => ())

      List(UUID.randomUUID, invalid.id, cards.head.id).foreach { id =>
        async(cardDao.invalidateMany(cards.map(_.id) :+ id).failed)(_ shouldBe NoEntityFound)
        async(storedCards)(_ shouldBe cards.toSet)
      }
    }

    "affect only the given labwork" in {
      val groups = List(group("a", students.head), group("b", students(1)))
      val other  = GroupDb("a", labworks(1).id, Set(students.head.id))

      async(for {
        _       <- groupDao.createMany(other :: groups)
        removed <- groupDao.invalidateByLabwork(lab.id)
        left    <- groupDao.get(atomic = false)
        members <- memberships
      } yield (removed.map(_.id).toSet, left, members))(
        _ shouldBe (groups.map(_.id).toSet, Seq(other.toUniqueEntity), Seq((other.id, students.head.id)))
      )
    }
  }

  "Updating many entities" should {

    "replace their related rows and set the time of modification" in {
      val groups  = List(group("a", students.head), group("b", students(1))).map(_.copy(lastModified = longAgo))
      val updated = groups.map(g => g.copy(members = g.members + students(2).id))

      async(for {
        _       <- groupDao.createMany(groups)
        result  <- groupDao.updateMany(updated)
        members <- memberships
        stale   <- groupDao.db.run(groupDao.tableQuery.filter(_.lastModified === longAgo).length.result)
      } yield (result, members, stale)) {
        case (result, members, stale) =>
          result shouldBe updated
          members shouldBe updated.flatMap(g => g.members.map((g.id, _))).sortBy(_.toString)
          stale shouldBe 0
      }
    }

    "keep the last version of a repeated entity" in {
      val g      = group("a", students.head)
      val second = g.copy(members = Set(students(2).id))

      async(for {
        _       <- groupDao.create(g)
        _       <- groupDao.updateMany(List(g.copy(members = Set(students(1).id)), second))
        members <- memberships
      } yield members)(_ shouldBe Seq((g.id, students(2).id)))
    }

    "change nothing if one is unknown, invalid or gets another key" in {
      val (a, b) = (group("a", students.head), group("b", students(1)))
      val valid  = a.copy(members = Set.empty)

      async(for {
        _ <- groupDao.createMany(List(a, b))
        _ <- groupDao.invalidate(b.id)
      } yield ())(_ => ())

      val otherKey = a.copy(label = "c")
      List(
        group("x")                         -> NoEntityFound,
        b.copy(members = Set.empty)        -> NoEntityFound,
        otherKey.copy(members = Set.empty) -> ModelAlreadyExists(
          otherKey.copy(members = Set.empty),
          a.copy(members = Set.empty)
        )
      ).foreach {
        case (wrong, error) =>
          async(groupDao.updateMany(List(valid, wrong)).failed)(_ shouldBe error)
          async(memberships)(_ shouldBe Seq((a.id, students.head.id)))
          async(groupDao.get(atomic = false))(_ shouldBe Seq(a.toUniqueEntity))
      }
    }
  }

  "Creating or updating many entities" should {
    "insert the new ones and overwrite the existing ones" in {
      val stored  = ReportCardEvaluationDb(students.head.id, lab.id, "a", bool = false, 0)
      val changed = stored.copy(bool = true, int = 3)
      val added   = ReportCardEvaluationDb(students.head.id, lab.id, "b", bool = true, 1)

      async(for {
        _      <- evaluationDao.create(stored)
        result <- evaluationDao.createOrUpdateMany(List(changed, added))
        all    <- evaluationDao.get(atomic = false)
      } yield (result, all.toSet))(
        _ shouldBe (List(changed, added), Set(changed.toUniqueEntity, added.toUniqueEntity))
      )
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
    "not be distracted by an invalid one" in {
      val old     = DegreeDb("old", "unique").copy(invalidated = Some(longAgo))
      val current = DegreeDb("current", "unique")

      async(for {
        _      <- degreeDao.db.run(degreeDao.tableQuery ++= List(old, current))
        degree <- degreeDao.getSingleWhere(_.abbreviation === "unique")
      } yield degree)(_.value shouldBe current.toUniqueEntity)
    }
  }
}
