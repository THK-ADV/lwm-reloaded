package dao

import java.sql.Date
import java.sql.Time
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.CrossInvalidated
import dao.helper.DatabaseExpander
import dao.helper.JsonSql
import dao.helper.TableFilter
import database._
import database.LabworkDb
import database.ReportCardEntryDb
import database.RoomDb
import database.UserDb
import models._
import models.AnnotationLike.AnnotationAtom
import slick.jdbc.PostgresProfile
import slick.jdbc.PostgresProfile.api._
import slick.lifted.Rep
import slick.lifted.TableQuery
import utils.date.DateTimeOps._

object ReportCardEntryDao extends TableFilter[ReportCardEntryTable] {

  def precisedAppointmentFilter(
      course: UUID,
      semester: UUID,
      date: Rep[Date],
      start: Rep[Time],
      end: Rep[Time],
      room: RoomTable
  ): TableFilterPredicate =
    r => {
      val entry       = r.memberOfCourse(course) && r.inSemester(semester)
      val ordinary    = room.id === r.room && start === r.start && end === r.end && date === r.date
      val rescheduled = isRescheduled(r, date, start, end, room.id)

      entry && (ordinary || rescheduled)
    }

  private def isRescheduled(
      r: ReportCardEntryTable,
      date: Rep[Date],
      start: Rep[Time],
      end: Rep[Time],
      room: Rep[UUID]
  ) =
    TableQuery[ReportCardRescheduledTable]
      .filter(rs =>
        rs.reportCardEntry === r.id &&
          rs.room === room &&
          rs.start === start &&
          rs.end === end &&
          rs.date === date
      )
      .exists

  def indexFilter(index: Int): TableFilterPredicate = _.assignmentIndex === index
}

trait ReportCardEntryDao
    extends AbstractDao[ReportCardEntryTable, ReportCardEntryDb, ReportCardEntryLike]
    with CrossInvalidated[ReportCardEntryTable, ReportCardEntryDb] {

  override val tableQuery = TableQuery[ReportCardEntryTable]

  val entryTypeQuery: TableQuery[ReportCardEntryTypeTable]     = TableQuery[ReportCardEntryTypeTable]
  val rescheduledQuery: TableQuery[ReportCardRescheduledTable] = TableQuery[ReportCardRescheduledTable]

  def attendeeEmailAddressesOf(labwork: UUID) = {
    val query = for {
      q <- filterValidOnly(e => TableFilter.labworkFilter(labwork).apply(e))
      u <- q.userFk
    } yield u.email

    db.run(query.distinct.result)
  }

  def numberOfStudents(course: UUID, labwork: UUID) = {
    val query = filterValidOnly(t => t.memberOfCourse(course) && t.labwork === labwork)
      .groupBy(_.user)
      .map(_._1)
      .length

    db.run(query.result)
  }

  protected override def toAtomic(
      query: Query[ReportCardEntryTable, ReportCardEntryDb, Seq]
  ): Future[Seq[ReportCardEntryLike]] =
    collectDependencies(query) {
      case (e, l, s, u) => makeAtomicModel(e, l, s, u)
    }

  override def toUniqueEntity(
      query: Query[ReportCardEntryTable, ReportCardEntryDb, Seq]
  ): Future[Seq[ReportCardEntryLike]] =
    collectDependencies(query) {
      case (e, _, _, _) => e.toUniqueEntity
    }

  private def baseQuery(query: Query[ReportCardEntryTable, ReportCardEntryDb, Seq]) =
    for {
      (q, ts) <- query.joinLeft(entryTypeQuery).on(_.id === _.reportCardEntry) if q.isValid
      l       <- q.labworkFk
      s       <- q.userFk
      r       <- q.roomFk
    } yield (q, l, s, r, ts)

  private def reschedulesQuery =
    for {
      rs <- rescheduledQuery if rs.isValid
      r  <- rs.roomFk
    } yield (rs, r)

  private def annotationQuery =
    for {
      q <- TableQuery[AnnotationTable] if q.isValid
      u <- q.userFk
    } yield (q, u)

  /**
   * Participants of an appointment: cards of the group at this slot and cards that were moved into it. `moved` compares
   * the latest reschedule of a card with the slot.
   */
  def participantsOf(course: UUID, scheduleEntry: UUID): Future[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    db.run(sql"""
      with slot as materialized (
        select s.* from "SCHEDULE_ENTRY" s
        join "LABWORK" l on l."ID" = s."LABWORK"
        where s."ID" = $scheduleEntry and l."COURSE" = $course
      ), cards as materialized (
        select r.* from slot
        join "GROUP_MEMBERSHIP" m on m."GROUP" = slot."GROUP"
        join "REPORT_CARD_ENTRY" r on r."STUDENT" = m."STUDENT"
          and (r."DATE", r."START", r."END", r."ROOM") = (slot."DATE", slot."START", slot."END", slot."ROOM")
        where r."INVALIDATED" is null
        union
        select r.* from slot
        join "REPORT_CARD_RESCHEDULED" m
          on (m."DATE", m."START", m."END", m."ROOM") = (slot."DATE", slot."START", slot."END", slot."ROOM")
        join "REPORT_CARD_ENTRY" r on r."ID" = m."REPORT_CARD_ENTRY"
        where r."INVALIDATED" is null
      )
      select coalesce(json_agg(json_build_object(
        'entry', json_build_object(
          'id', r."ID",
          'label', r."LABEL",
          'assignmentIndex', r."ASSIGNMENT_INDEX",
          'labwork', json_build_object('course', l."COURSE"),
          'student', #${person("u")},
          'entryTypes', #${entryTypes("r")}
        ),
        'annotations', (
          select count(*) from "REPORT_CARD_ENTRY" c
          join "ANNOTATIONS" a on a."REPORT_CARD_ENTRY" = c."ID"
          where c."STUDENT" = r."STUDENT" and c."LABWORK" = r."LABWORK" and a."INVALIDATED" is null
        ),
        'moved', (
          select case when (m."DATE", m."START", m."END", m."ROOM")
            = (slot."DATE", slot."START", slot."END", slot."ROOM") then 'in' else 'out' end
          from "REPORT_CARD_RESCHEDULED" m
          where m."REPORT_CARD_ENTRY" = r."ID" and m."INVALIDATED" is null
          order by m."LAST_MODIFIED" desc limit 1
        )
      )), '[]')
      from cards r
      cross join slot
      join "LABWORK" l on l."ID" = r."LABWORK"
      join "USERS" u on u."ID" = r."STUDENT"
    """.as[RawJson].head)
  }

  def withReschedules(
      query: Query[ReportCardEntryTable, ReportCardEntryDb, Seq],
      atomic: Boolean
  ): Future[Seq[(ReportCardEntryLike, Set[ReportCardRescheduledLike])]] = {
    val action = baseQuery(query)
      .joinLeft(reschedulesQuery)
      .on(_._1.id === _._1.reportCardEntry)
      .result
      .map(
        _.groupBy(_._1._1.id)
          .map {
            case (_, dependencies) =>
              val (e, l, s, r) = makeEntry(dependencies.map(_._1))
              val rs           = dependencies.flatMap(_._2)

              if (atomic)
                (makeAtomicModel(e, l, s, r), rs.map(a => makeRescheduleAtom(a._1, a._2)).toSet)
              else
                (e.toUniqueEntity, rs.map(a => a._1.toUniqueEntity).toSet)
          }
          .toSeq
      )

    db.run(action)
  }

  def withAnnotationsAndReschedules(
      query: Query[ReportCardEntryTable, ReportCardEntryDb, Seq],
      atomic: Boolean
  ): Future[Seq[(ReportCardEntryLike, Set[AnnotationLike], Set[ReportCardRescheduledLike])]] = {
    val action = baseQuery(query)
      .joinLeft(annotationQuery)
      .on(_._1.id === _._1.reportCardEntry)
      .joinLeft(reschedulesQuery)
      .on(_._1._1.id === _._1.reportCardEntry)
      .result
      .map(
        _.groupBy(_._1._1._1.id)
          .map {
            case (_, dependencies) =>
              val (e, l, s, r) = makeEntry(dependencies.map(_._1._1))
              val as           = dependencies.flatMap(_._1._2)
              val rs           = dependencies.flatMap(_._2)

              if (atomic)
                (
                  makeAtomicModel(e, l, s, r),
                  as.map(a => makeAnnotationAtom(a._1, a._2)).toSet,
                  rs.map(a => makeRescheduleAtom(a._1, a._2)).toSet
                )
              else
                (
                  e.toUniqueEntity,
                  as.map(a => a._1.toUniqueEntity).toSet,
                  rs.map(a => a._1.toUniqueEntity).toSet
                )
          }
          .toSeq
      )

    db.run(action)
  }

  private def makeRescheduleAtom(rs: ReportCardRescheduledDb, r: RoomDb): ReportCardRescheduledLike =
    ReportCardRescheduledAtom(
      rs.date.localDate,
      rs.start.localTime,
      rs.end.localTime,
      r.toUniqueEntity,
      rs.reason,
      rs.lastModified.dateTime,
      rs.id
    )

  private def makeEntry(rts: Seq[(ReportCardEntryDb, LabworkDb, UserDb, RoomDb, Option[ReportCardEntryTypeDb])]) = {
    val (e, l, u, r, _) = rts.head
    (e.copy(entryTypes = rts.flatMap(_._5).toSet), l, u, r)
  }

  private def makeAtomicModel(
      entry: ReportCardEntryDb,
      labwork: LabworkDb,
      student: UserDb,
      room: RoomDb
  ): ReportCardEntryLike =
    ReportCardEntryAtom(
      student.toUniqueEntity,
      labwork.toUniqueEntity,
      entry.label,
      entry.date.localDate,
      entry.start.localTime,
      entry.end.localTime,
      room.toUniqueEntity,
      entry.entryTypes.map(_.toUniqueEntity),
      entry.assignmentIndex,
      entry.id
    )

  private def makeAnnotationAtom(a: AnnotationDb, u: UserDb): AnnotationLike =
    AnnotationAtom(
      a.reportCardEntry,
      u.toUniqueEntity,
      a.message,
      a.lastModified.dateTime,
      a.id
    )

  private def collectDependencies(
      query: Query[ReportCardEntryTable, ReportCardEntryDb, Seq]
  )(build: ((ReportCardEntryDb, LabworkDb, UserDb, RoomDb)) => ReportCardEntryLike) = {
    val action = baseQuery(query).result.map(
      _.groupBy(_._1.id)
        .map {
          case (_, dependencies) =>
            build(makeEntry(dependencies))
        }
        .toSeq
    )

    db.run(action)
  }

  def withEntryTypes(
      preds: List[ReportCardEntryTable => Rep[Boolean]]
  ): DBIOAction[Seq[ReportCardEntryDb], NoStream, Effect.Read] =
    filterBy(preds)
      .joinLeft(entryTypeQuery)
      .on(_.id === _.reportCardEntry)
      .result
      .map(
        _.groupBy(_._1.id)
          .map {
            case (_, rows) =>
              rows.head._1.copy(entryTypes = rows.iterator.flatMap(_._2).toSet)
          }
          .toSeq
      )

  protected override def existsQuery(entity: ReportCardEntryDb): Query[ReportCardEntryTable, ReportCardEntryDb, Seq] = {
    filterBy(
      List(
        TableFilter.labworkFilter(entity.labwork),
        TableFilter.userFilter(entity.student),
        ReportCardEntryDao.indexFilter(entity.assignmentIndex)
      )
    )
  }

  protected override def shouldUpdate(existing: ReportCardEntryDb, toUpdate: ReportCardEntryDb): Boolean = {
    existing.assignmentIndex == toUpdate.assignmentIndex &&
    existing.labwork == toUpdate.labwork &&
    existing.student == toUpdate.student
  }

  protected override val databaseExpander: Option[DatabaseExpander[ReportCardEntryDb]] = Some(
    new DatabaseExpander[ReportCardEntryDb] {

      override def expandCreationOf[E <: Effect](
          entities: ReportCardEntryDb*
      ): DBIOAction[Seq[ReportCardEntryDb], NoStream, Effect.Write & Any] = {
        for {
          _ <- entryTypeQuery ++= entities.flatMap(_.entryTypes)
        } yield entities
      }

      override def expandDeleteOf(entity: ReportCardEntryDb) = {
        for {
          _ <- entryTypeQuery.filter(t => t.reportCardEntry === entity.id).delete
        } yield entity
      }

      override def expandUpdateOf(entity: ReportCardEntryDb) =
        DBIO.successful(entity) // entry only
    }
  )

  protected override val schemas: List[PostgresProfile.DDL] = List(
    tableQuery.schema,
    entryTypeQuery.schema
  )
}

final class ReportCardEntryDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext)
    extends ReportCardEntryDao
