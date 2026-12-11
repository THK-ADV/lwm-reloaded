package dao

import java.time.LocalDate
import java.time.LocalTime
import java.util.UUID

import database._
import models._
import play.api.inject.guice.GuiceableModule
import slick.jdbc.PostgresProfile.api._
import slick.lifted.TableQuery
import utils.date.DateTimeOps._

final class AbstractScheduleEntryDaoSpec
    extends AbstractExpandableDaoSpec[ScheduleEntryTable, ScheduleEntryDb, ScheduleEntryLike] {

  import scala.concurrent.ExecutionContext.Implicits.global

  import AbstractDaoSpec._

  protected override def name: String = "scheduleEntry"

  protected override val dbEntity: ScheduleEntryDb = ScheduleEntryDb(
    labworks.head.id,
    LocalTime.now.sqlTime,
    LocalTime.now.plusHours(1).sqlTime,
    LocalDate.now.sqlDate,
    rooms.head.id,
    Set.empty,
    groups.head.id
  )

  protected override val invalidDuplicateOfDbEntity: ScheduleEntryDb =
    dbEntity.copy()

  protected override val invalidUpdateOfDbEntity: ScheduleEntryDb =
    dbEntity.copy(labwork = UUID.randomUUID, group = UUID.randomUUID)

  protected override val validUpdateOnDbEntity: ScheduleEntryDb =
    dbEntity.copy(room = rooms.last.id, start = dbEntity.start.localTime.plusHours(1).sqlTime)

  protected override val dbEntities: List[ScheduleEntryDb] = {
    for {
      labwork <- labworks.slice(1, 5)
      group   <- groups.slice(1, 6)
    } yield {
      import scala.util.Random.nextInt

      val date  = LocalDate.now.plusDays(nextInt(3))
      val start = LocalTime.now.withHour(nextInt(20))
      val end   = start.plusHours(1)

      ScheduleEntryDb(
        labwork.id,
        start.sqlTime,
        end.plusHours(1).sqlTime,
        date.sqlDate,
        randomRoom.id,
        Set.empty,
        group.id
      )
    }
  }

  protected override val lwmAtom: ScheduleEntryLike = atom(dbEntity)

  protected override val dependencies: DBIOAction[Unit, NoStream, Effect.Write] = DBIO.seq(
    TableQuery[DegreeTable].forceInsertAll(degrees),
    TableQuery[UserTable].forceInsertAll(employees ++ students /* ++ privateSupervisors*/ ),
    TableQuery[SemesterTable].forceInsertAll(semesters),
    TableQuery[CourseTable].forceInsertAll(courses),
    TableQuery[LabworkTable].forceInsertAll(labworks /* ++ privateLabs*/ ),
    TableQuery[RoomTable].forceInsertAll(rooms),
    TableQuery[GroupTable].forceInsertAll(groups),
    TableQuery[GroupMembershipTable].forceInsertAll(groupMemberships)
  )

  protected override val toAdd: List[ScheduleEntryDb] = {
    for {
      labwork <- labworks.slice(5, 9)
      group   <- groups.slice(6, 11)
    } yield {
      import scala.util.Random.nextInt

      val date        = LocalDate.now.plusDays(nextInt(3))
      val start       = LocalTime.now.withHour(nextInt(20))
      val end         = start.plusHours(1)
      val supervisors = takeSomeOf(employees).map(_.id).toSet

      ScheduleEntryDb(
        labwork.id,
        start.sqlTime,
        end.plusHours(1).sqlTime,
        date.sqlDate,
        randomRoom.id,
        supervisors,
        group.id
      )
    }
  }

  protected override val numberOfUpdates: Int = (toAdd.size * 0.3).toInt

  protected override val numberOfDeletions: Int = (toAdd.size * 0.3).toInt

  protected override def update(toUpdate: List[ScheduleEntryDb]): List[ScheduleEntryDb] =
    toUpdate.map { e =>
      e.copy(
        room = randomRoom.id,
        supervisor = takeSomeOf(employees).map(_.id).toSet,
        date = e.date.localDate.plusDays(1).sqlDate
      )
    }

  protected override def atom(dbModel: ScheduleEntryDb): ScheduleEntryLike = {
    val labwork = for {
      l   <- labworks.find(_.id == dbModel.labwork)
      s   <- semesters.find(_.id == l.semester)
      d   <- degrees.find(_.id == l.degree)
      c   <- courses.find(_.id == l.course)
      lec <- employees.find(_.id == c.lecturer)
      ca = CourseAtom(c.label, c.description, c.abbreviation, lec.toUniqueEntity, c.semesterIndex, c.id)
    } yield LabworkAtom(
      l.label,
      l.description,
      s.toUniqueEntity,
      ca,
      d.toUniqueEntity,
      l.subscribable,
      l.published,
      l.id
    )

    ScheduleEntryAtom(
      labwork.get,
      dbModel.start.localTime,
      dbModel.end.localTime,
      dbModel.date.localDate,
      rooms.find(_.id == dbModel.room).get.toUniqueEntity,
      employees.filter(u => dbModel.supervisor.contains(u.id)).map(_.toUniqueEntity).toSet,
      groups.find(_.id == dbModel.group).get.toUniqueEntity,
      dbModel.id
    )
  }

  protected override def expanderSpecs(
      dbModel: ScheduleEntryDb,
      isDefined: Boolean
  ): DBIOAction[Unit, NoStream, Effect.Read] = {
    dao.scheduleEntrySupervisorQuery.filter(_.scheduleEntry === dbModel.id).result.map { sups =>
      sups.map(_.supervisor) should contain theSameElementsAs (if (isDefined) dbModel.supervisor else Nil)
    }
  }

  protected override val dao: ScheduleEntryDao = app.injector.instanceOf(classOf[ScheduleEntryDao])

  protected override def bindings: Seq[GuiceableModule] = Seq.empty
}
