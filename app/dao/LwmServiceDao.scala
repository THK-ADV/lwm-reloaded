package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.serviceResource.ExplicitEvaluationType
import dao.helper.JsonSql
import dao.helper.TableFilter
import database._
import slick.jdbc.PostgresProfile.api._

trait LwmServiceDao {

  /**
   * Adds a student to a group of a schedule. The student gets an application if there is none and copies of the report
   * cards of another member. Returns the number of copied cards.
   */
  def insertStudentToGroup(course: UUID, student: UUID, labwork: UUID, group: UUID): Future[Int]

  /** Takes the membership, the application and the report cards from a student. Returns the number of cards. */
  def removeStudentFromGroup(course: UUID, student: UUID, labwork: UUID, group: UUID): Future[Int]

  /**
   * Moves a student to another group. The report cards get the appointments of a member of that group. Returns the
   * number of cards.
   */
  def moveStudentToGroup(course: UUID, student: UUID, labwork: UUID, srcGroup: UUID, destGroup: UUID): Future[Int]

  /** Decides on a student explicitly and takes the membership. Returns the number of evaluations. */
  def evaluateExplicit(
      course: UUID,
      student: UUID,
      labwork: UUID,
      group: UUID,
      kind: ExplicitEvaluationType
  ): Future[Int]
}

final class LwmServiceDaoImpl @Inject() (
    db: Database,
    labworkApplicationDao: LabworkApplicationDao,
    groupDao: GroupDao,
    implicit val ctx: ExecutionContext
) extends LwmServiceDao {

  import TableFilter.labworkFilter
  import TableFilter.userFilter
  import utils.Ops.ensure

  def insertStudentToGroup(course: UUID, student: UUID, labwork: UUID, group: UUID): Future[Int] =
    changeGroups(course, labwork, group)(for {
      _           <- join(student, group)
      application <- labworkApplicationDao.filterBy(List(labworkFilter(labwork), userFilter(student))).exists.result
      _           <-
        if (application) DBIO.successful(())
        else labworkApplicationDao.tableQuery += LabworkApplicationDb(labwork, student, Set.empty)
      copied <- withMemberOf(group, labwork, except = student) { member =>
        for {
          duplicates <- cardsOf(labwork, student)
            .filter(_.assignmentIndex in cardsOf(labwork, member).map(_.assignmentIndex))
            .exists
            .result
          _      <- ensure(!duplicates, s"student $student already has report cards in labwork $labwork")
          copied <- copyCards(labwork, member, student)
        } yield copied
      }
    } yield copied)

  def removeStudentFromGroup(course: UUID, student: UUID, labwork: UUID, group: UUID): Future[Int] = {
    val cards = cardsOf(labwork, student)

    changeGroups(course, labwork, group)(for {
      _       <- LabworkScope.ensureUnevaluated(labwork, Some(student))
      _       <- ensureRemaining(group, "removal")
      _       <- leave(student, group)
      _       <- labworkApplicationDao.tableQuery.filter(a => a.labwork === labwork && a.user === student).delete
      removed <- cards.delete
    } yield removed)
  }

  def moveStudentToGroup(
      course: UUID,
      student: UUID,
      labwork: UUID,
      srcGroup: UUID,
      destGroup: UUID
  ): Future[Int] =
    changeGroups(course, labwork, srcGroup, destGroup)(for {
      _     <- ensureRemaining(srcGroup, "moving")
      _     <- leave(student, srcGroup)
      _     <- join(student, destGroup)
      moved <- withMemberOf(destGroup, labwork, except = student) { member =>
        for {
          indices <- cardsOf(labwork, student).map(_.assignmentIndex).result
          others  <- cardsOf(labwork, member).map(_.assignmentIndex).result
          _       <- ensure(
            indices.size == others.size,
            "both src- and dest- reportCardEntries must have the same size"
          )
          _ <- ensure(
            (indices ++ others).forall(_ >= 0),
            "could not copy reportCardEntries because this operation is only supported on cards with a valid assignmentIndex"
          )
          moved <- copyAppointments(labwork, member, student)
        } yield moved
      }
    } yield moved)

  override def evaluateExplicit(
      course: UUID,
      student: UUID,
      labwork: UUID,
      group: UUID,
      kind: ExplicitEvaluationType
  ): Future[Int] =
    changeGroups(course, labwork, group)(for {
      evaluations <- ReportCardEvaluationDao.decision(labwork, student, kind == ExplicitEvaluationType.FastForward)
      _           <- leave(student, group)
    } yield evaluations)

  private def changeGroups[A](course: UUID, labwork: UUID, groups: UUID*)(action: DBIO[A]): Future[A] =
    db.run((for {
      _     <- LabworkScope.lock(course, labwork)
      found <- groupDao.rows.filter(g => g.labwork === labwork && g.id.inSet(groups)).length.result
      _     <- ensure(found == groups.size, "the groups must belong to the labwork")
      a     <- action
    } yield a).transactionally)

  private def membership(student: UUID, group: UUID) =
    groupDao.groupMembershipQuery.filter(m => m.group === group && m.user === student)

  private def join(student: UUID, group: UUID): DBIO[Any] =
    for {
      exists <- membership(student, group).exists.result
      _      <- ensure(!exists, s"student $student is already in group $group")
      _      <- groupDao.groupMembershipQuery += GroupMembership(group, student)
    } yield ()

  private def leave(student: UUID, group: UUID): DBIO[Any] =
    membership(student, group).delete
      .flatMap(removed => ensure(removed > 0, s"student $student is not a member of group $group"))

  private def ensureRemaining(group: UUID, change: String): DBIO[Unit] =
    groupDao.groupMembershipQuery
      .filter(_.group === group)
      .length
      .result
      .flatMap(size => ensure(size > 1, s"there must be at least one member left after $change"))

  /** Any other member serves as template. An empty group only works while the labwork has no report cards. */
  private def withMemberOf(group: UUID, labwork: UUID, except: UUID)(copy: UUID => DBIO[Int]): DBIO[Int] =
    groupDao.groupMembershipQuery
      .filter(m => m.group === group && m.user =!= except)
      .sortBy(_.id)
      .map(_.user)
      .result
      .headOption
      .flatMap {
        case Some(member) => copy(member)
        case None         =>
          for {
            started <- TableQuery[ReportCardEntryTable].filter(_.labwork === labwork).exists.result
            _       <- ensure(!started, s"group $group has no member whose report cards could be copied")
          } yield 0
      }

  private def cardsOf(labwork: UUID, student: UUID) =
    TableQuery[ReportCardEntryTable].filter(c => c.labwork === labwork && c.user === student)

  private def copyCards(labwork: UUID, from: UUID, to: UUID): DBIO[Int] = {
    import database.LwmPostgresProfile.api.actionBasedSQLInterpolation
    import JsonSql.setUuid

    sqlu"""
      with source as materialized (
        select gen_random_uuid() as id, r.* from "REPORT_CARD_ENTRY" r
        where r."LABWORK" = $labwork and r."STUDENT" = $from
      ), types as (
        insert into "REPORT_CARD_ENTRY_TYPE" ("ID", "REPORT_CARD_ENTRY", "ENTRY_TYPE", "INT", "LAST_MODIFIED")
        select gen_random_uuid(), s.id, t."ENTRY_TYPE", 0, localtimestamp(3) from source s
        join "REPORT_CARD_ENTRY_TYPE" t on t."REPORT_CARD_ENTRY" = s."ID"
      )
      insert into "REPORT_CARD_ENTRY" (
        "ID", "STUDENT", "LABWORK", "LABEL", "DATE", "START", "END", "ROOM", "ASSIGNMENT_INDEX", "LAST_MODIFIED"
      )
      select id, $to, "LABWORK", "LABEL", "DATE", "START", "END", "ROOM", "ASSIGNMENT_INDEX", localtimestamp(3)
      from source
    """
  }

  /** Both students have the same number of cards. They are paired in the order of the assignments. */
  private def copyAppointments(labwork: UUID, from: UUID, to: UUID): DBIO[Int] = {
    import database.LwmPostgresProfile.api.actionBasedSQLInterpolation
    import JsonSql.setUuid

    sqlu"""
      with cards as (
        select *, row_number() over (partition by "STUDENT" order by "ASSIGNMENT_INDEX") as position
        from "REPORT_CARD_ENTRY"
        where "LABWORK" = $labwork and "STUDENT" in ($from, $to)
      )
      update "REPORT_CARD_ENTRY" c
      set "DATE" = s."DATE", "START" = s."START", "END" = s."END", "ROOM" = s."ROOM", "LAST_MODIFIED" = localtimestamp(3)
      from cards s
      join cards t on t.position = s.position and t."STUDENT" = $to
      where s."STUDENT" = $from and c."ID" = t."ID"
    """
  }
}
