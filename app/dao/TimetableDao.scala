package dao

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql
import dao.helper.NoEntityFound
import dao.helper.TableFilter
import database._
import models._
import models.helper.TimetablePlan
import slick.jdbc.GetResult
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._
import utils.Ops.ensure

trait TimetableDao extends WriteDao[TimetableTable, TimetableDb] {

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
    transaction(for {
      _      <- LabworkScope.lock(course, timetable.labwork)
      _      <- ensureExisting(timetable.localBlacklist)
      _      <- action(timetable)
      result <- json(timetable.id)
    } yield result)

  /** An open page still sends blacklists that were deleted in the meantime. */
  private def ensureExisting(blacklists: Set[UUID]): DBIO[Unit] =
    blacklistQuery
      .filter(_.id.inSet(blacklists))
      .length
      .result
      .flatMap(found =>
        ensure(
          found == blacklists.size,
          "Eine Blacklist des Rahmenplans wurde inzwischen gelöscht. Bitte die Seite neu laden."
        )
      )

  /** Adds a new local blacklist to the timetable. Its label and time slot must be unique on that day. */
  def addBlacklist(course: UUID, timetable: UUID, blacklist: BlacklistDb): Future[RawJson] =
    transaction(for {
      _      <- lock(course, timetable)
      _      <- ensureLocalAndUnique(timetable, blacklist)
      _      <- blacklistQuery += blacklist
      _      <- timetableBlacklistQuery += TimetableBlacklist(timetable, blacklist.id)
      _      <- touch(timetable)
      result <- json(timetable)
    } yield result)

  /** Changes a local blacklist of the timetable unless another course uses it as well. */
  def updateBlacklist(course: UUID, timetable: UUID, blacklist: BlacklistDb): Future[RawJson] = {
    val ofTimetable = timetableBlacklistQuery.filter(b => b.timetable === timetable && b.blacklist === blacklist.id)
    val elsewhere   = timetableBlacklistQuery
      .filter(_.blacklist === blacklist.id)
      .join(tableQuery)
      .on(_.timetable === _.id)
      .join(TableQuery[LabworkTable])
      .on(_._2.labwork === _.id)
      .filter(_._2.course =!= course)

    transaction(for {
      _       <- lock(course, timetable)
      _       <- ensureLocalAndUnique(timetable, blacklist)
      shared  <- elsewhere.exists.result
      _       <- ensure(!shared, "blacklist is also used by another course")
      updated <- blacklistQuery
        .filter(b => b.id === blacklist.id && !b.global && ofTimetable.exists)
        .map(b => (b.label, b.date, b.start, b.end, b.lastModified))
        .update((blacklist.label, blacklist.date, blacklist.start, blacklist.end, blacklist.lastModified))
      _      <- ensure(updated == 1, "blacklist is not a local blacklist of the timetable")
      _      <- touch(timetable)
      result <- json(timetable)
    } yield result)
  }

  /** Takes a blacklist off the timetable. Only delete local blacklists after their last use. */
  def removeBlacklist(course: UUID, timetable: UUID, blacklist: UUID): Future[RawJson] = {
    transaction(for {
      _ <- lock(course, timetable)
      // Different labworks may concurrently unlink the same local blacklist.
      _       <- blacklistQuery.filter(_.id === blacklist).map(_.id).forUpdate.result
      removed <- timetableBlacklistQuery.filter(b => b.timetable === timetable && b.blacklist === blacklist).delete
      _       <- ensure(removed > 0, "blacklist is not a local blacklist of the timetable")
      _       <- touch(timetable)
      _       <- blacklistQuery
        .filter(b => b.id === blacklist && !b.global)
        .filterNot(b => timetableBlacklistQuery.filter(_.blacklist === b.id).exists)
        .delete
      result <- json(timetable)
    } yield result)
  }

  /** Fails unless the timetable belongs to the course and serializes changes to its labwork. */
  private def lock(course: UUID, timetable: UUID): DBIO[Unit] =
    filterBy(List(idFilter(timetable), courseFilter(course))).map(_.labwork).result.headOption.flatMap {
      case Some(labwork) => LabworkScope.lock(course, labwork)
      case None          => DBIO.failed(NoEntityFound)
    }

  private def touch(timetable: UUID) =
    rows.filter(_.id === timetable).map(_.lastModified).update(LocalDateTime.now.timestamp)

  /** Another blacklist of the timetable on the same day must neither share the label nor the time slot. */
  private def ensureLocalAndUnique(timetable: UUID, blacklist: BlacklistDb): DBIO[Unit] = {
    val conflicts = timetableBlacklistQuery
      .filter(_.timetable === timetable)
      .join(blacklistQuery)
      .on(_.blacklist === _.id)
      .filter {
        case (_, b) =>
          b.id =!= blacklist.id && b.date === blacklist.date &&
          (b.label === blacklist.label || b.start === blacklist.start && b.end === blacklist.end)
      }

    ensure(!blacklist.global, "only local blacklists can be added to a timetable") >>
      conflicts.exists.result.flatMap(exists => ensure(!exists, "the timetable already blocks this label or slot"))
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

    implicit val getEntry: GetResult[TimetableEntry] = GetResult(
      using r => TimetableEntry(r.<<[Seq[UUID]].toSet, r.<<, r.<<, r.nextTime().localTime, r.nextTime().localTime)
    )
    implicit val getInterval: GetResult[Interval] =
      GetResult(using r => Interval(r.nextDate().localDate, r.nextTime().localTime, r.nextTime().localTime))

    db.run(for {
      tables <- sql"""
        select "ID", "START" from "TIMETABLE"
        where "LABWORK" = $labwork limit 2
      """.as[(UUID, java.sql.Date)]
      _ <- ensure(tables.nonEmpty, "timetable entries must be set")
      _ <- ensure(tables.size == 1, "more than one timetable found")
      (id, start) = tables.head
      entries <- sql"""
        select array(
          select s."SUPERVISOR" from "TIMETABLE_ENTRY_SUPERVISOR" s where s."TIMETABLE_ENTRY" = e."ID"
        ), e."ROOM", e."DAY_INDEX", e."START", e."END"
        from "TIMETABLE_ENTRY" e where e."TIMETABLE" = $id
      """.as[TimetableEntry]
      _       <- ensure(entries.nonEmpty, "timetable entries must be set")
      blocked <- sql"""
        select b."DATE", b."START", b."END" from "TIMETABLE_BLACKLIST" x
        join "BLACKLIST" b on b."ID" = x."BLACKLIST"
        where x."TIMETABLE" = $id
      """.as[Interval]
    } yield TimetablePlan(start.localDate, entries, blocked))
  }

  protected override def existsQuery(entity: TimetableDb): Query[TimetableTable, TimetableDb, Seq] = {
    filterBy(List(labworkFilter(entity.labwork)))
  }

  protected override def shouldUpdate(existing: TimetableDb, toUpdate: TimetableDb): Boolean = {
    existing.labwork == toUpdate.labwork
  }

  protected override def insertRelated(entity: TimetableDb): DBIO[Any] = {
    val timetableEntries = entity.entries.map { entry =>
      TimetableEntryDb(
        entity.id,
        entry.room,
        entry.supervisor,
        entry.dayIndex,
        entry.start.sqlTime,
        entry.end.sqlTime
      )
    }

    DBIO.seq(
      timetableEntryQuery ++= timetableEntries,
      timetableEntrySupervisorQuery ++= timetableEntries.flatMap { entry =>
        entry.supervisor.map(supervisor => TimetableEntrySupervisor(entry.id, supervisor))
      },
      timetableBlacklistQuery ++= entity.localBlacklist.map(TimetableBlacklist(entity.id, _))
    )
  }

  protected override def deleteRelated(id: UUID): DBIO[Any] =
    timetableEntryQuery.filter(_.timetable === id).delete >> timetableBlacklistQuery.filter(_.timetable === id).delete
}

final class TimetableDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext) extends TimetableDao
