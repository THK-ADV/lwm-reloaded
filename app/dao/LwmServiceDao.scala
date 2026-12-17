package dao

import java.time.LocalDateTime
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.serviceResource.ExplicitEvaluationType
import dao.helper.Core
import dao.helper.JsonSql
import dao.helper.TableFilter
import database._
import database.helper.LdapUserStatus
import models._
import service.ReportCardEvaluationService
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

trait LwmServiceDao extends Core {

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

  /** Replaces the evaluations of a student and takes the membership. Returns the number of evaluations. */
  def evaluateExplicit(
      course: UUID,
      student: UUID,
      labwork: UUID,
      group: UUID,
      kind: ExplicitEvaluationType
  ): Future[Int]

  def mergeUser(originSystemId: String, dropSystemId: String): Future[List[String]]

  def duplicateStudents(): Future[Map[String, Seq[Student]]]

  def usersWithoutRegistrationId(): Future[Seq[Student]]
}

final class LwmServiceDaoImpl @Inject() (
    val db: Database,
    val executionContext: ExecutionContext,
    val labworkApplicationDao: LabworkApplicationDao,
    val groupDao: GroupDao,
    val reportCardEntryDao: ReportCardEntryDao,
    val userDao: UserDao,
    val reportCardEvaluationDao: ReportCardEvaluationDao,
    implicit val ctx: ExecutionContext
) extends LwmServiceDao {

  import TableFilter.labworkFilter
  import TableFilter.userFilter
  import utils.Ops.ensure
  import utils.Ops.unwrap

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
    val now   = LocalDateTime.now.timestamp
    val cards = cardsOf(labwork, student)

    changeGroups(course, labwork, group)(for {
      _ <- ensureRemaining(group, "removal")
      _ <- leave(student, group)
      _ <- labworkApplicationDao.invalidateSingleQuery(
        labworkApplicationDao.filterBy(List(labworkFilter(labwork), userFilter(student)))
      )
      _       <- reportCardEntryDao.entryTypeQuery.filter(_.reportCardEntry in cards.map(_.id)).delete
      removed <- cards.map(c => (c.lastModified, c.invalidated)).update((now, Some(now)))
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
  ): Future[Int] = {
    val evaluations = kind match {
      case ExplicitEvaluationType.FastForward => ReportCardEvaluationService.fastForwardStudent(student, labwork)
      case ExplicitEvaluationType.Fire        => ReportCardEvaluationService.fireStudent(student, labwork)
    }
    val replaced = reportCardEvaluationDao.tableQuery
      .filter(e => e.labwork === labwork && e.user === student && e.isValid)

    changeGroups(course, labwork, group)(for {
      _ <- replaced.delete
      _ <- reportCardEvaluationDao.tableQuery ++= evaluations
      _ <- leave(student, group)
    } yield evaluations.size)
  }

  private def changeGroups[A](course: UUID, labwork: UUID, groups: UUID*)(action: DBIO[A]): Future[A] =
    db.run((for {
      _     <- LabworkScope.lock(course, labwork)
      found <- groupDao.filterValidOnly(g => g.labwork === labwork && g.id.inSet(groups)).length.result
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

  /**
   * Copies from the member whose report cards stand for the group. An empty group has nothing to copy, which is fine as
   * long as the labwork has no report cards.
   */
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
            started <- reportCardEntryDao.filterValidOnly(_.labwork === labwork).exists.result
            _       <- ensure(!started, s"group $group has no member whose report cards could be copied")
          } yield 0
      }

  private def cardsOf(labwork: UUID, student: UUID) =
    reportCardEntryDao.tableQuery.filter(c => c.labwork === labwork && c.user === student && c.isValid)

  private def copyCards(labwork: UUID, from: UUID, to: UUID): DBIO[Int] = {
    import database.LwmPostgresProfile.api.actionBasedSQLInterpolation
    import JsonSql.setUuid

    sqlu"""
      with source as materialized (
        select gen_random_uuid() as id, r.* from "REPORT_CARD_ENTRY" r
        where r."LABWORK" = $labwork and r."STUDENT" = $from and r."INVALIDATED" is null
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
        where "LABWORK" = $labwork and "STUDENT" in ($from, $to) and "INVALIDATED" is null
      )
      update "REPORT_CARD_ENTRY" c
      set "DATE" = s."DATE", "START" = s."START", "END" = s."END", "ROOM" = s."ROOM", "LAST_MODIFIED" = localtimestamp(3)
      from cards s
      join cards t on t.position = s.position and t."STUDENT" = $to
      where s."STUDENT" = $from and c."ID" = t."ID"
    """
  }

  /**
   * Moves everything the dropped student has to the origin and removes the dropped account, or changes nothing at all.
   * Users with a role in a course can't be dropped, nor can those who took part in the same labwork with both accounts,
   * because nobody can tell which record counts. Other references, such as written annotations, fail the deletion.
   */
  def mergeUser(originSystemId: String, dropSystemId: String): Future[List[String]] = {
    import dao.helper.JsonSql._

    def merge(origin: UUID, drop: UUID) =
      for {
        _ <- ensure(origin != drop, "origin and drop must be different users")
        // Writers lock a labwork before foreign keys take locks on users. Follow that order and
        // sort both sets so overlapping merges cannot acquire the same rows in opposite orders.
        _ <- sql"""
          select "ID" from "LABWORK" where "ID" in (
            select "LABWORK" from "LABWORKAPPLICATIONS" where "APPLICANT" in ($origin, $drop)
            union all
            select "LABWORK" from "REPORT_CARD_ENTRY" where "STUDENT" in ($origin, $drop)
            union all
            select "LABWORK" from "REPORT_CARD_EVALUATION" where "STUDENT" in ($origin, $drop)
            union all
            select g."LABWORK" from "GROUP_MEMBERSHIP" m join "GROUP" g on g."ID" = m."GROUP"
            where m."STUDENT" in ($origin, $drop)
          ) order by "ID" for no key update""".as[UUID]
        users <- sql"""
          select "ID" from "USERS" where "ID" in ($origin, $drop) and "INVALIDATED" is null
          order by "ID" for update""".as[UUID]
        _             <- ensure(users.size == 2, "both accounts must still be active")
        courseRelated <- sql"""
          select exists (select from "AUTHORITIES"
            where "USER" = $drop and "COURSE" is not null and "INVALIDATED" is null)""".as[Boolean].head
        _ <- ensure(!courseRelated, s"$dropSystemId is still related to a course")

        conflicts <- sql"""
          select distinct l."LABEL" || ' (' || s."ABBREVIATION" || ')' from (
            select "LABWORK" from "LABWORKAPPLICATIONS"
            where "APPLICANT" in ($origin, $drop) and "INVALIDATED" is null
            group by "LABWORK" having count(distinct "APPLICANT") > 1
            union all
            select "LABWORK" from "REPORT_CARD_ENTRY"
            where "STUDENT" in ($origin, $drop) and "INVALIDATED" is null
            group by "LABWORK" having count(distinct "STUDENT") > 1
            union all
            select "LABWORK" from "REPORT_CARD_EVALUATION"
            where "STUDENT" in ($origin, $drop) and "INVALIDATED" is null
            group by "LABWORK" having count(distinct "STUDENT") > 1
            union all
            select g."LABWORK" from "GROUP_MEMBERSHIP" m join "GROUP" g on g."ID" = m."GROUP"
            where m."STUDENT" in ($origin, $drop) and g."INVALIDATED" is null
            group by g."LABWORK" having count(distinct m."STUDENT") > 1 and count(distinct g."ID") > 1
          ) c
          join "LABWORK" l on l."ID" = c."LABWORK"
          join "SEMESTERS" s on s."ID" = l."SEMESTER"
          order by 1""".as[String]
        _ <- ensure(
          conflicts.isEmpty,
          s"$originSystemId and $dropSystemId both took part in ${conflicts.mkString(", ")}"
        )

        // Nobody is their own friend or a friend twice after the merge.
        _ <- sqlu"""
          delete from "LABWORKAPPLICATION_FRIEND" f using "LABWORKAPPLICATIONS" a
          where a."ID" = f."LABWORKAPPLICATION" and (
            (a."APPLICANT" in ($origin, $drop) and f."FRIEND" in ($origin, $drop))
            or (f."FRIEND" = $drop and exists (select from "LABWORKAPPLICATION_FRIEND" o
              where o."LABWORKAPPLICATION" = a."ID" and o."FRIEND" = $origin))
          )"""
        friends <- sqlu"""update "LABWORKAPPLICATION_FRIEND" set "FRIEND" = $origin where "FRIEND" = $drop"""
        apps    <- sqlu"""
          update "LABWORKAPPLICATIONS" set "APPLICANT" = $origin, "LAST_MODIFIED" = localtimestamp
          where "APPLICANT" = $drop"""

        _ <- sqlu"""
          delete from "GROUP_MEMBERSHIP" m where m."STUDENT" = $drop
          and exists (select from "GROUP_MEMBERSHIP" o where o."GROUP" = m."GROUP" and o."STUDENT" = $origin)"""
        groups <- sqlu"""update "GROUP_MEMBERSHIP" set "STUDENT" = $origin where "STUDENT" = $drop"""

        cards <- sqlu"""
          update "REPORT_CARD_ENTRY" set "STUDENT" = $origin, "LAST_MODIFIED" = localtimestamp
          where "STUDENT" = $drop"""
        evals <- sqlu"""
          update "REPORT_CARD_EVALUATION" set "STUDENT" = $origin, "LAST_MODIFIED" = localtimestamp
          where "STUDENT" = $drop"""

        auths <- sqlu"""delete from "AUTHORITIES" where "USER" = $drop"""
        users <- sqlu"""delete from "USERS" where "ID" = $drop"""
      } yield List(
        s"mergeApps $apps",
        s"mergeFriends $friends",
        s"mergeGroups $groups",
        s"mergeReportCards $cards",
        s"mergeEvals $evals",
        s"deleteAuths $auths",
        s"deleteStudents $users"
      )

    for {
      origin <- getUser(originSystemId)
      drop   <- getUser(dropSystemId)
      res    <- db.run(merge(origin.id, drop.id).transactionally)
    } yield res
  }

  override def duplicateStudents(): Future[Map[String, Seq[Student]]] = {
    val registered = userDao
      .filterValidOnly(UserDao.statusFilter(LdapUserStatus.StudentStatus))
      .filterNot(withoutRegistrationId)
    val duplicates =
      registered.groupBy(_.registrationId).map((id, users) => (id, users.length)).filter(_._2 > 1).map(_._1)

    students(registered.filter(_.registrationId.in(duplicates))).map(_.groupBy(_.registrationId))
  }

  override def usersWithoutRegistrationId(): Future[Seq[Student]] =
    students(
      userDao.filterValidOnly(UserDao.statusFilter(LdapUserStatus.StudentStatus)).filter(withoutRegistrationId)
    )

  private def students(query: Query[UserTable, UserDb, Seq]): Future[Seq[Student]] =
    db.run(query.result).map(_.map(_.toUniqueEntity).collect { case s: Student => s })

  private def withoutRegistrationId(user: UserTable): Rep[Boolean] =
    user.registrationId.getOrElse("").inSet(Set("", "0000000000"))

  private def getUser(systemId: String) =
    unwrap(userDao.getBySystemId(systemId, atomic = false), () => s"no user found for systemId $systemId")
}
