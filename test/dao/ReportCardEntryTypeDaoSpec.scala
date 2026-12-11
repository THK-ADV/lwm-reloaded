package dao

import java.util.UUID

import database._
import models.ReportCardEntryType
import play.api.inject.guice.GuiceableModule
import slick.dbio.DBIO
import slick.dbio.Effect
import slick.jdbc.PostgresProfile.api._
import slick.lifted.TableQuery

final class ReportCardEntryTypeDaoSpec
    extends AbstractDaoSpec[ReportCardEntryTypeTable, ReportCardEntryTypeDb, ReportCardEntryType] {

  import scala.util.Random.nextBoolean
  import scala.util.Random.nextInt

  import AbstractDaoSpec._

  "A ReportCardEntryTypeDaoSpec also" should {
    "update certain fields of entryType properly" in {
      import scala.util.Random.shuffle

      val cards      = populateReportCardEntries(1, 8)(labworks, students)
      val entryTypes = cards.flatMap(_.entryTypes)

      val shuffled = shuffle(entryTypes)
      val first    = shuffled.head
      val second   = shuffled(1)
      val third    = shuffled(2)
      val fourth   = shuffled(3)
      val fifth    = shuffled(4)
      val sixth    = shuffled(5)
      val seven    = shuffled(6)
      val eight    = shuffled(7)

      runAsyncSequence(
        dao.tableQuery.delete,
        TableQuery[ReportCardEntryTable].delete,
        TableQuery[ReportCardEntryTable].forceInsertAll(cards),
        dao.tableQuery.forceInsertAll(entryTypes)
      )

      async(dao.updateFields(first.id, Some(true), 0))(_ == 3)
      async(dao.updateFields(second.id, Some(true), 10))(_ == 3)
      async(dao.updateFields(third.id, Some(false), 0))(_ == 3)
      async(dao.updateFields(fourth.id, Some(false), 5))(_ == 3)
      async(dao.updateFields(fifth.id, None, 0))(_ == 3)
      async(dao.updateFields(sixth.id, None, 3))(_ == 3)
      async(dao.updateFields(seven.id, seven.bool, 5))(_ == 2)
      async(dao.updateFields(eight.id, eight.bool, eight.int))(_ == 0)

      async(dao.getMany(shuffled.take(8).map(_.id)))(_.foreach { e =>
        e.id match {
          case first.id =>
            e.bool shouldBe Some(true)
            e.int shouldBe 0
          case second.id =>
            e.bool shouldBe Some(true)
            e.int shouldBe 10
          case third.id =>
            e.bool shouldBe Some(false)
            e.int shouldBe 0
          case fourth.id =>
            e.bool shouldBe Some(false)
            e.int shouldBe 5
          case fifth.id =>
            e.bool shouldBe None
            e.int shouldBe 0
          case sixth.id =>
            e.bool shouldBe None
            e.int shouldBe 3
          case seven.id =>
            e.bool shouldBe seven.bool
            e.int shouldBe 5
          case eight.id =>
            e.bool shouldBe eight.bool
            e.int shouldBe eight.int
          case _ => fail("no id found")
        }
      })
    }
  }

  private val cards = populateReportCardEntries(5, 5)(labworks, students)

  protected override def name: String = "reportCardEntryType"

  protected override val dbEntity: ReportCardEntryTypeDb =
    ReportCardEntryTypeDb(cards.head.id, "entryType", Some(true), 10)

  protected override val invalidDuplicateOfDbEntity: ReportCardEntryTypeDb = dbEntity.copy(id = UUID.randomUUID)

  protected override val invalidUpdateOfDbEntity: ReportCardEntryTypeDb =
    dbEntity.copy(entryType = "new type", reportCardEntry = UUID.randomUUID())

  protected override val validUpdateOnDbEntity: ReportCardEntryTypeDb = dbEntity.copy(bool = Some(false), int = 3)

  protected override val dbEntities: List[ReportCardEntryTypeDb] = cards.tail.flatMap { card =>
    (0 until 5).map(i =>
      ReportCardEntryTypeDb(card.id, i.toString, if (nextBoolean()) Some(nextBoolean()) else None, nextInt(10))
    )
  }

  protected override val lwmAtom: ReportCardEntryType = dbEntity.toUniqueEntity

  protected override val dependencies: DBIOAction[Unit, NoStream, Effect.Write] = DBIO.seq(
    TableQuery[DegreeTable].forceInsertAll(degrees),
    TableQuery[UserTable].forceInsertAll(employees ++ students),
    TableQuery[SemesterTable].forceInsertAll(semesters),
    TableQuery[CourseTable].forceInsertAll(courses),
    TableQuery[LabworkTable].forceInsertAll(labworks),
    TableQuery[RoomTable].forceInsertAll(rooms),
    TableQuery[ReportCardEntryTable].forceInsertAll(cards)
  )

  protected override val dao: ReportCardEntryTypeDao = app.injector.instanceOf(classOf[ReportCardEntryTypeDao])

  protected override def bindings: Seq[GuiceableModule] = Seq.empty
}
