package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import controllers.serviceResource.ExplicitEvaluationType
import dao.helper.Core
import dao.helper.TableFilter
import database._
import database.helper.LdapUserStatus
import models._
import service.ReportCardEvaluationService
import slick.jdbc.PostgresProfile.api._

trait LwmServiceDao extends Core {

  protected def labworkApplicationDao: LabworkApplicationDao

  protected def groupDao: GroupDao

  protected def reportCardEntryDao: ReportCardEntryDao

  protected def reportCardEvaluationDao: ReportCardEvaluationDao

  def insertStudentToGroup(
      student: UUID,
      labwork: UUID,
      group: UUID
  ): Future[(GroupMembership, LabworkApplication, Seq[ReportCardEntry], Option[UUID])]

  def removeStudentFromGroup(
      student: UUID,
      labwork: UUID,
      group: UUID
  ): Future[(Boolean, LabworkApplication, Seq[ReportCardEntry])]

  def moveStudentToGroup(
      student: UUID,
      labwork: UUID,
      srcGroup: UUID,
      destGroup: UUID
  ): Future[(Boolean, GroupMembership, Seq[ReportCardEntry], Seq[ReportCardEntry], Seq[ReportCardEntry])]

  def evaluateExplicit(
      student: UUID,
      labwork: UUID,
      group: UUID,
      kind: ExplicitEvaluationType
  ): Future[(Seq[ReportCardEvaluation], GroupLike)]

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
  import utils.Ops.unwrap

  def insertStudentToGroup(
      student: UUID,
      labwork: UUID,
      group: UUID
  ): Future[(GroupMembership, LabworkApplication, Seq[ReportCardEntry], Option[UUID])] = {
    val result = for {
      membership <- groupDao.add(student, group)
      maybeApp   <- labworkApplicationDao.filterBy(List(labworkFilter(labwork), userFilter(student))).result.headOption
      app        <- maybeApp.fold(labworkApplicationDao.createQuery(LabworkApplicationDb(labwork, student, Set.empty)))(
        DBIO.successful
      )
      srcStudent <- groupDao.firstStudentIn(group)
      srcCards   <- DBIO.sequenceOption(srcStudent.map(s => reportCards(labwork, s)))
      copied = srcCards.getOrElse(Seq.empty).map { card =>
        val newId         = UUID.randomUUID
        val newEntryTypes = card.entryTypes.map(t => ReportCardEntryTypeDb(newId, t.entryType))

        ReportCardEntryDb(
          student,
          labwork,
          card.label,
          card.date,
          card.start,
          card.end,
          card.room,
          newEntryTypes,
          card.assignmentIndex,
          id = newId
        )
      }
      destCards <- reportCardEntryDao.createManyQuery(copied)
    } yield (membership, app.toUniqueEntity, destCards.map(_.toUniqueEntity), srcStudent)

    db.run(result.transactionally)
  }

  // TODO remove entry types
  def removeStudentFromGroup(
      student: UUID,
      labwork: UUID,
      group: UUID
  ): Future[(Boolean, LabworkApplication, Seq[ReportCardEntry])] = {
    val result = for {
      shouldContinue <- groupDao.groupHasAtLeastTwoMembers(group)
      _              <- ensure(shouldContinue, () => "there must be at least one member left after removal")

      removedMembership <- groupDao.remove(student, group)
      application = labworkApplicationDao.filterBy(List(labworkFilter(labwork), userFilter(student)))
      removedApplication <- labworkApplicationDao.invalidateSingleQuery(application)
      cards              <- reportCards(labwork, student)
      removedCards       <- DBIO.sequence(cards.map(c => reportCardEntryDao.invalidateSingle(c.id)))
    } yield (removedMembership > 0, removedApplication.toUniqueEntity, removedCards.map(_.toUniqueEntity))

    db.run(result.transactionally)
  }

  def moveStudentToGroup(
      student: UUID,
      labwork: UUID,
      srcGroup: UUID,
      destGroup: UUID
  ): Future[(Boolean, GroupMembership, Seq[ReportCardEntry], Seq[ReportCardEntry], Seq[ReportCardEntry])] = {
    val validCards = (cards: Seq[ReportCardEntryDb]) => cards.forall(_.assignmentIndex >= 0)

    val result = for {
      shouldContinue <- groupDao.groupHasAtLeastTwoMembers(srcGroup)
      _              <- ensure(shouldContinue, () => "there must be at least one member left after moving")

      maybeDestStudent <- groupDao.firstStudentIn(destGroup)
      destStudent = maybeDestStudent.get
      srcStudentCards  <- reportCards(labwork, student).map(_.sortBy(_.assignmentIndex))
      destStudentCards <- reportCards(labwork, destStudent).map(_.sortBy(_.assignmentIndex))
      _                <- ensure(
        srcStudentCards.size == destStudentCards.size,
        () => "both src- and dest- reportCardEntries must have the same size"
      )
      removedMembership <- groupDao.remove(student, srcGroup)
      newMembership     <- groupDao.add(student, destGroup)

      updatedSrcCards <-
        if (validCards(destStudentCards) && validCards(srcStudentCards)) {
          val copiedCards = destStudentCards
            .zip(srcStudentCards)
            .map {
              case (dest, src) => src.copy(date = dest.date, start = dest.start, end = dest.end, room = dest.room)
            }

          DBIO.sequence(copiedCards.map(reportCardEntryDao.updateQuery))
        } else
          DBIO.failed(
            new Throwable(
              "could not copy reportCardEntries because this operation is only supported on cards with a valid assignmentIndex"
            )
          )
    } yield (
      removedMembership > 0,
      newMembership,
      srcStudentCards.map(_.toUniqueEntity),
      destStudentCards.map(_.toUniqueEntity),
      updatedSrcCards.map(_.toUniqueEntity)
    )

    db.run(result.transactionally)
  }

  override def evaluateExplicit(
      student: UUID,
      labwork: UUID,
      group: UUID,
      kind: ExplicitEvaluationType
  ): Future[(Seq[ReportCardEvaluation], GroupLike)] = {
    import controllers.ReportCardEvaluationController.toDb

    def eval(): List[ReportCardEvaluation] =
      kind match {
        case ExplicitEvaluationType.FastForward =>
          ReportCardEvaluationService.fastForwardStudent(student, labwork)
        case ExplicitEvaluationType.Fire =>
          ReportCardEvaluationService.fireStudent(student, labwork)
      }

    val action = for {
      existing <- reportCardEvaluationDao.filterBy(List(labworkFilter(labwork), userFilter(student))).result
      _        <- reportCardEvaluationDao.deleteManyHardQuery(existing.map(_.id).toList)
      evals    <- reportCardEvaluationDao.createManyQuery(eval().map(toDb))
      _        <- groupDao.remove(student, group)
    } yield evals

    for {
      evals <- db.run(action.transactionally)
      group <- groupDao.getSingle(group)
    } yield (evals.map(_.toUniqueEntity), group.get)
  }

  private def ensure(predicate: Boolean, orMsg: () => String): DBIOAction[Unit, NoStream, Effect] =
    if (predicate) DBIO.successful(()) else DBIO.failed(new Throwable(orMsg()))

  private def reportCards(labwork: UUID, student: UUID): DBIOAction[Seq[ReportCardEntryDb], NoStream, Effect.Read] =
    reportCardEntryDao.withEntryTypes(List(labworkFilter(labwork), userFilter(student)))

  /**
   * Moves everything the dropped student has to the origin and removes the dropped account, or changes nothing at all.
   * Users with a role in a course can't be dropped. Other references, such as written annotations, fail the deletion.
   */
  def mergeUser(originSystemId: String, dropSystemId: String): Future[List[String]] = {
    import dao.helper.JsonSql._

    def merge(origin: UUID, drop: UUID) =
      for {
        _             <- ensure(origin != drop, () => "origin and drop must be different users")
        courseRelated <- sql"""
          select exists (select from "AUTHORITIES"
            where "USER" = $drop and "COURSE" is not null and "INVALIDATED" is null)""".as[Boolean].head
        _ <- ensure(!courseRelated, () => s"$dropSystemId is still related to a course")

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
