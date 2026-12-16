package dao

import java.time.LocalDate
import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.DatabaseExpander
import dao.helper.JsonSql
import dao.helper.NoEntityFound
import dao.helper.TableFilter
import database._
import models._
import models.helper.TimetablePlan
import slick.jdbc
import slick.jdbc.GetResult
import slick.jdbc.PostgresProfile
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._
import utils.Ops.ensure

trait TimetableDao extends AbstractDao[TimetableTable, TimetableDb, Timetable] {

  import TableFilter.courseFilter
  import TableFilter.idFilter
  import TableFilter.labworkFilter

  override val tableQuery = TableQuery[TimetableTable]

  val timetableBlacklistQuery: TableQuery[TimetableBlacklistTable]             = TableQuery[TimetableBlacklistTable]
  val timetableEntryQuery: TableQuery[TimetableEntryTable]                     = TableQuery[TimetableEntryTable]
  val timetableEntrySupervisorQuery: TableQuery[TimetableEntrySupervisorTable] =
    TableQuery[TimetableEntrySupervisorTable]

  private val blacklistQuery = TableQuery[BlacklistTable]

  /** The timetable of a labwork, `null` if there is none. */
  def ofLabwork(course: UUID, labwork: UUID): Future[RawJson] =
    db.run(filterBy(List(labworkFilter(labwork), courseFilter(course))).map(_.id).result.headOption.flatMap {
      case Some(id) => json(id)
      case None     => DBIO.successful(RawJson("null"))
    })

  def createIn(course: UUID, timetable: TimetableDb): Future[RawJson] =
    write(course, timetable)(createQuery)

  def updateIn(course: UUID, timetable: TimetableDb): Future[RawJson] =
    write(course, timetable)(updateQuery)

  private def write(course: UUID, timetable: TimetableDb)(action: TimetableDb => DBIO[TimetableDb]): Future[RawJson] =
    transaction(LabworkScope.lock(course, timetable.labwork) >> action(timetable) >> json(timetable.id))

  /** Takes a blacklist off the timetable. A blacklist that is not global belongs to the timetable and is invalidated. */
  def removeBlacklist(course: UUID, timetable: UUID, blacklist: UUID): Future[RawJson] = {
    val now      = LocalDateTime.now.timestamp
    val existing = filterBy(List(idFilter(timetable), courseFilter(course)))

    transaction(for {
      _       <- existing.map(_.id).result.headOption.flatMap(_.fold[DBIO[UUID]](DBIO.failed(NoEntityFound))(DBIO.successful))
      removed <- timetableBlacklistQuery.filter(b => b.timetable === timetable && b.blacklist === blacklist).delete
      _       <- ensure(removed > 0, "blacklist is not a local blacklist of the timetable")
      _       <- existing.map(_.lastModified).update(now)
      _       <- blacklistQuery
        .filter(b => b.id === blacklist && !b.global && b.isValid)
        .map(b => (b.lastModified, b.invalidated))
        .update((now, Some(now)))
      result <- json(timetable)
    } yield result)
  }

  private def json(timetable: UUID): DBIO[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    sql"""
      select json_build_object(
        'id', t."ID",
        'start', t."START",
        'labwork', json_build_object('id', l."ID", 'course', l."COURSE"),
        'entries', (
          select coalesce(json_agg(json_build_object(
            'dayIndex', e."DAY_INDEX",
            #${time("e")},
            'room', #${roomLabel("r")},
            'supervisor', (
              select coalesce(json_agg(#${person("u")}), '[]') from "TIMETABLE_ENTRY_SUPERVISOR" s
              join "USERS" u on u."ID" = s."SUPERVISOR"
              where s."TIMETABLE_ENTRY" = e."ID"
            )
          ) order by e."DAY_INDEX", e."START"), '[]')
          from "TIMETABLE_ENTRY" e
          join "ROOMS" r on r."ID" = e."ROOM"
          where e."TIMETABLE" = t."ID"
        ),
        'localBlacklist', (
          select coalesce(json_agg(json_build_object(
            'id', b."ID", 'label', b."LABEL", 'global', b."GLOBAL", #${slot("b")}
          ) order by b."DATE", b."START"), '[]')
          from "TIMETABLE_BLACKLIST" x
          join "BLACKLIST" b on b."ID" = x."BLACKLIST"
          where x."TIMETABLE" = t."ID"
        )
      )
      from "TIMETABLE" t
      join "LABWORK" l on l."ID" = t."LABWORK"
      where t."ID" = $timetable
    """.as[RawJson].head
  }

  /** What a schedule is generated from. */
  def planOf(labwork: UUID): Future[TimetablePlan] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    implicit val getEntry: GetResult[(LocalDate, TimetableEntry)] = GetResult(
      using r =>
        (
          r.nextDate().localDate,
          TimetableEntry(r.<<[Seq[UUID]].toSet, r.<<, r.<<, r.nextTime().localTime, r.nextTime().localTime)
        )
    )
    implicit val getInterval: GetResult[Interval] =
      GetResult(using r => Interval(r.nextDate().localDate, r.nextTime().localTime, r.nextTime().localTime))

    db.run(for {
      entries <- sql"""
        select t."START", array(
          select s."SUPERVISOR" from "TIMETABLE_ENTRY_SUPERVISOR" s where s."TIMETABLE_ENTRY" = e."ID"
        ), e."ROOM", e."DAY_INDEX", e."START", e."END"
        from "TIMETABLE" t
        join "TIMETABLE_ENTRY" e on e."TIMETABLE" = t."ID"
        where t."LABWORK" = $labwork and t."INVALIDATED" is null
      """.as[(LocalDate, TimetableEntry)]
      _       <- ensure(entries.nonEmpty, "timetable entries must be set")
      blocked <- sql"""
        select b."DATE", b."START", b."END" from "TIMETABLE" t
        join "TIMETABLE_BLACKLIST" x on x."TIMETABLE" = t."ID"
        join "BLACKLIST" b on b."ID" = x."BLACKLIST"
        where t."LABWORK" = $labwork and t."INVALIDATED" is null
      """.as[Interval]
    } yield TimetablePlan(entries.head._1, entries.map(_._2), blocked))
  }

  protected override def toAtomic(query: Query[TimetableTable, TimetableDb, Seq]): Future[Seq[Timetable]] =
    toUniqueEntity(query)

  protected override def toUniqueEntity(query: Query[TimetableTable, TimetableDb, Seq]): Future[Seq[Timetable]] = {
    val entries = timetableEntryQuery.joinLeft(timetableEntrySupervisorQuery).on(_.id === _.timetableEntry)

    db.run(for {
      timetables <- query.result
      blacklists <- timetableBlacklistQuery.filter(_.timetable in query.map(_.id)).result
      entries    <- entries.filter(_._1.timetable in query.map(_.id)).result
    } yield {
      val blacklistsOf = blacklists.groupMap(_.timetable)(_.blacklist)
      val entriesOf    = entries.groupBy(_._1.timetable)
      timetables.map { t =>
        val rows = entriesOf.getOrElse(t.id, Seq.empty).groupMap(_._1)(_._2.map(_.supervisor))
        t.copy(
          entries = rows.map {
            case (e, supervisors) =>
              TimetableEntry(supervisors.flatten.toSet, e.room, e.dayIndex, e.start.localTime, e.end.localTime)
          }.toSet,
          localBlacklist = blacklistsOf.getOrElse(t.id, Seq.empty).toSet
        ).toUniqueEntity
      }
    })
  }

  protected override def existsQuery(entity: TimetableDb): Query[TimetableTable, TimetableDb, Seq] = {
    filterBy(List(labworkFilter(entity.labwork)))
  }

  protected override def shouldUpdate(existing: TimetableDb, toUpdate: TimetableDb): Boolean = {
    existing.labwork == toUpdate.labwork
  }

  protected override val databaseExpander
      : Option[DatabaseExpander[TimetableDb]] = Some(new DatabaseExpander[TimetableDb] {
    override def expandCreationOf[X <: Effect](
        entities: TimetableDb*
    ): jdbc.PostgresProfile.api.DBIOAction[Seq[TimetableDb], jdbc.PostgresProfile.api.NoStream, Effect.Write & Any] = {
      val timetableEntries = entities.flatMap { timetable =>
        timetable.entries.map { entry =>
          TimetableEntryDb(
            timetable.id,
            entry.room,
            entry.supervisor,
            entry.dayIndex,
            entry.start.sqlTime,
            entry.end.sqlTime
          )
        }
      }

      for {
        _ <- timetableEntryQuery ++= timetableEntries
        _ <- timetableEntrySupervisorQuery ++= timetableEntries.flatMap { entry =>
          entry.supervisor.map(supervisor => TimetableEntrySupervisor(entry.id, supervisor))
        }
        _ <- timetableBlacklistQuery ++= entities.flatMap(t => t.localBlacklist.map(bl => TimetableBlacklist(t.id, bl)))
      } yield entities
    }

    override def expandDeleteOf(entity: TimetableDb) = {
      val timetableEntries = timetableEntryQuery.filter(_.timetable === entity.id).map(_.id)

      for {
        _ <- timetableEntrySupervisorQuery.filter(_.timetableEntry in timetableEntries).delete
        _ <- timetableEntryQuery.filter(_.id in timetableEntries).delete
        _ <- timetableBlacklistQuery.filter(_.timetable === entity.id).delete
      } yield entity
    }

    override def expandUpdateOf(entity: TimetableDb) =
      for {
        d <- expandDeleteOf(entity)
        c <- expandCreationOf(d)
      } yield c.head
  })

  protected override val schemas: List[PostgresProfile.DDL] = List(
    tableQuery.schema,
    timetableBlacklistQuery.schema,
    timetableEntryQuery.schema,
    timetableEntrySupervisorQuery.schema
  )
}

final class TimetableDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext) extends TimetableDao
