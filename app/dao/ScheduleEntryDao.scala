package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.CrossInvalidated
import dao.helper.DatabaseExpander
import dao.helper.JsonSql
import dao.helper.TableFilter
import database._
import models._
import slick.jdbc.PostgresProfile
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._

object ScheduleEntryDao extends TableFilter[ScheduleEntryTable] {
  def supervisorFilter(supervisor: UUID): TableFilterPredicate =
    e => TableQuery[ScheduleEntrySupervisorTable].filter(s => s.scheduleEntry === e.id && s.user === supervisor).exists
}

trait ScheduleEntryDao
    extends AbstractDao[ScheduleEntryTable, ScheduleEntryDb, ScheduleEntryLike]
    with CrossInvalidated[ScheduleEntryTable, ScheduleEntryDb] {

  override val tableQuery = TableQuery[ScheduleEntryTable]

  val scheduleEntrySupervisorQuery: TableQuery[ScheduleEntrySupervisorTable] = TableQuery[ScheduleEntrySupervisorTable]
  protected val groupQuery: TableQuery[GroupTable]                           = TableQuery[GroupTable]
  protected val groupMembershipQuery: TableQuery[GroupMembershipTable]       = TableQuery[GroupMembershipTable]

  /** Header data of the appointment page. */
  def details(course: UUID, scheduleEntry: UUID): Future[Option[RawJson]] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    db.run(sql"""
      select json_build_object(
        'id', s."ID",
        #${slot("s")},
        'labwork', json_build_object('label', l."LABEL"),
        'group', json_build_object('label', g."LABEL"),
        'room', #${roomLabel("r")},
        'supervisor', (
          select coalesce(json_agg(#${person("u")}), '[]') from "SCHEDULE_ENTRY_SUPERVISOR" v
          join "USERS" u on u."ID" = v."SUPERVISOR"
          where v."SCHEDULE_ENTRY" = s."ID"
        )
      )
      from "SCHEDULE_ENTRY" s
      join "LABWORK" l on l."ID" = s."LABWORK"
      join "GROUP" g on g."ID" = s."GROUP"
      join "ROOMS" r on r."ID" = s."ROOM"
      where s."ID" = $scheduleEntry and l."COURSE" = $course and s."INVALIDATED" is null
    """.as[RawJson].headOption)
  }

  protected override def toAtomic(
      query: Query[ScheduleEntryTable, ScheduleEntryDb, Seq]
  ): Future[Seq[ScheduleEntryLike]] =
    collectDependencies(query) {
      case ((e, r, lab, c, d, s, lec), g, subs) =>
        val labwork = {
          val course = CourseAtom(c.label, c.description, c.abbreviation, lec.toUniqueEntity, c.semesterIndex, c.id)
          LabworkAtom(
            lab.label,
            lab.description,
            s.toUniqueEntity,
            course,
            d.toUniqueEntity,
            lab.subscribable,
            lab.published,
            lab.id
          )
        }

        ScheduleEntryAtom(
          labwork,
          e.start.localTime,
          e.end.localTime,
          e.date.localDate,
          r.toUniqueEntity,
          subs.map(_._2.toUniqueEntity).toSet,
          g.toUniqueEntity,
          e.id
        )
    }

  protected override def toUniqueEntity(
      query: Query[ScheduleEntryTable, ScheduleEntryDb, Seq]
  ): Future[Seq[ScheduleEntryLike]] =
    collectDependencies(query) {
      case ((e, _, _, _, _, _, _), _, subs) =>
        ScheduleEntry(
          e.labwork,
          e.start.localTime,
          e.end.localTime,
          e.date.localDate,
          e.room,
          subs.map(_._1.supervisor).toSet,
          e.group,
          e.id
        )
    }

  protected override def existsQuery(entity: ScheduleEntryDb): Query[ScheduleEntryTable, ScheduleEntryDb, Seq] = {
    filterBy(List(TableFilter.idFilter(entity.id)))
  }

  protected override def shouldUpdate(existing: ScheduleEntryDb, toUpdate: ScheduleEntryDb): Boolean = {
    existing.labwork == toUpdate.labwork && existing.group == toUpdate.group
  }

  private def collectDependencies(query: Query[ScheduleEntryTable, ScheduleEntryDb, Seq])(
      build: (
          (ScheduleEntryDb, RoomDb, LabworkDb, CourseDb, DegreeDb, SemesterDb, UserDb),
          GroupDb,
          Seq[(ScheduleEntrySupervisor, UserDb)]
      ) => ScheduleEntryLike
  ) = {
    val mandatory = for {
      q   <- query
      r   <- q.roomFk
      g   <- q.groupFk
      l   <- q.labworkFk
      c   <- l.courseFk
      d   <- l.degreeFk
      s   <- l.semesterFk
      lec <- c.userFk
    } yield (q, r, g, l, c, d, s, lec)

    val supervisors = for {
      s <- scheduleEntrySupervisorQuery
      u <- s.userFk
    } yield (s, u)

    val group = groupQuery.joinLeft(groupMembershipQuery).on(_.id === _.group)

    val action = mandatory
      .joinLeft(supervisors)
      .on(_._1.id === _._1.scheduleEntry)
      .joinLeft(group)
      .on(_._1._1.group === _._1.id)
      .result
      .map(
        _.groupBy(_._1._1._1.id)
          .map {
            case (_, dependencies) =>
              val (((se, r, g, l, c, d, s, lec), _), _) = dependencies.head
              val sups                                  = dependencies.flatMap(_._1._2)
              val gm                                    = dependencies.flatMap(_._2.flatMap(_._2))

              build((se, r, l, c, d, s, lec), g.copy(members = gm.map(_.student).toSet), sups)
          }
          .toSeq
      )

    db.run(action)
  }

  protected override val databaseExpander: Option[DatabaseExpander[ScheduleEntryDb]] = Some(
    new DatabaseExpander[ScheduleEntryDb] {
      override def expandCreationOf[E <: Effect](entities: ScheduleEntryDb*) =
        for {
          _ <- scheduleEntrySupervisorQuery ++= entities.flatMap { e =>
            e.supervisor.map(u => ScheduleEntrySupervisor(e.id, u))
          }
        } yield entities

      override def expandDeleteOf(entity: ScheduleEntryDb) =
        for {
          _ <- scheduleEntrySupervisorQuery.filter(_.scheduleEntry === entity.id).delete
        } yield entity

      override def expandUpdateOf(entity: ScheduleEntryDb) =
        for {
          d <- expandDeleteOf(entity)
          c <- expandCreationOf(d)
        } yield c.head
    }
  )

  def competitive(
      labwork: LabworkAtom,
      atomic: Boolean,
      considerSemesterIndex: Boolean = true
  ): Future[Seq[ScheduleEntryLike]] = {
    val comps = tableQuery
      .flatMap(t =>
        t.labworkFk
          .withFilter(l => l.isValid && l.id =!= labwork.id)
          .flatMap(l =>
            (if (considerSemesterIndex)
               l.courseFk.withFilter(c => c.isValid && c.semesterIndex === labwork.course.semesterIndex)
             else l.courseFk)
              .flatMap(_ =>
                l.semesterFk
                  .withFilter(s => s.isValid && s.id === labwork.semester.id)
                  .flatMap(_ =>
                    l.degreeFk
                      .withFilter(d => d.isValid && d.id === labwork.degree.id)
                      .map(_ => t)
                  )
              )
          )
      )

    filterValidOnly(comps).retrieve(atomic)
  }

  protected override val schemas: List[PostgresProfile.DDL] = List(
    tableQuery.schema,
    scheduleEntrySupervisorQuery.schema
  )
}

final class ScheduleEntryDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext)
    extends ScheduleEntryDao
