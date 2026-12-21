package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.DatabaseExpander
import dao.helper.JsonSql
import database._
import models._
import models.helper.Applicant
import slick.jdbc
import slick.jdbc.GetResult
import slick.jdbc.PostgresProfile
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps._

object LabworkApplicationDao {
  private val fields =
    s"""'id', a."ID", 'lastModified', ${JsonSql.lastModified("a")}, 'applicant', ${JsonSql.person("u")}, 'friends', (
       |  select coalesce(json_agg(json_build_object('id', b."ID", 'campusId', coalesce(b."CAMPUS_ID", '???'))), '[]')
       |  from "LABWORKAPPLICATION_FRIEND" f join "USERS" b on b."ID" = f."FRIEND"
       |  where f."LABWORKAPPLICATION" = a."ID"
       |)""".stripMargin
}

trait LabworkApplicationDao extends AbstractDao[LabworkApplicationTable, LabworkApplicationDb, LabworkApplication] {

  import dao.helper.TableFilter.labworkFilter
  import dao.helper.TableFilter.userFilter

  override val tableQuery: TableQuery[LabworkApplicationTable]   = TableQuery[LabworkApplicationTable]
  val lappFriendQuery: TableQuery[LabworkApplicationFriendTable] = TableQuery[LabworkApplicationFriendTable]

  final def friendsOf(applicant: Rep[UUID], labwork: UUID): Query[UserTable, UserDb, Seq] = {
    for {
      app     <- filterValidOnly(l => l.user === applicant && l.labwork === labwork)
      friends <- lappFriendQuery if friends.labworkApplication === app.id
      friend  <- friends.userFk if friend.isValid && friend != applicant
    } yield friend
  }

  /** The applications of a labwork, without the labwork itself. */
  def ofLabwork(course: UUID, labwork: UUID): Future[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    db.run(sql"""
      select coalesce(json_agg(json_build_object(#${LabworkApplicationDao.fields})), '[]')
      from "LABWORKAPPLICATIONS" a
      join "LABWORK" l on l."ID" = a."LABWORK"
      join "USERS" u on u."ID" = a."APPLICANT"
      where a."LABWORK" = $labwork and l."COURSE" = $course and a."INVALIDATED" is null
    """.as[RawJson].head)
  }

  /** `course` limits the labwork for course members. Students apply without it. */
  def submit(application: LabworkApplicationDb, course: Option[UUID]): Future[RawJson] =
    write(application, course)(createQuery)

  /** The applicant and the labwork of the stored application have to match. */
  def revise(application: LabworkApplicationDb, course: Option[UUID]): Future[RawJson] =
    rejection(application).fold(write(application, course)(updateQuery))(Future.failed)

  private def write(application: LabworkApplicationDb, course: Option[UUID])(
      action: LabworkApplicationDb => DBIO[LabworkApplicationDb]
  ): Future[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    val json = sql"""
      select json_build_object('labwork', json_build_object('id', a."LABWORK"), #${LabworkApplicationDao.fields})
      from "LABWORKAPPLICATIONS" a
      join "USERS" u on u."ID" = a."APPLICANT"
      where a."ID" = ${application.id}
    """.as[RawJson].head

    val lock = course match {
      case Some(id) => LabworkScope.lock(id, application.labwork)
      case None     => LabworkScope.lockRegistration(application.labwork, application.friends + application.applicant)
    }
    transaction(lock >> action(application) >> json)
  }

  /** Applicants with their friends. */
  def preferences(labwork: UUID): Future[Vector[(UUID, Set[UUID])]] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    implicit val getPreference: GetResult[(UUID, Set[UUID])] = GetResult(using r => (r.<<, r.<<[Seq[UUID]].toSet))

    db.run(sql"""
      select a."APPLICANT", array(
        select f."FRIEND" from "LABWORKAPPLICATION_FRIEND" f where f."LABWORKAPPLICATION" = a."ID"
      )
      from "LABWORKAPPLICATIONS" a
      where a."LABWORK" = $labwork and a."INVALIDATED" is null
      order by a."ID"
    """.as[(UUID, Set[UUID])])
  }

  /** Rows of the applicant sheet. */
  def applicants(labwork: UUID): DBIO[Seq[Applicant]] =
    (for {
      a <- filterBy(List(labworkFilter(labwork)))
      u <- a.userFk
    } yield (u, a.lastModified))
      .sortBy { case (u, _) => (u.lastname, u.firstname) }
      .map { case (u, lastModified) => (u.campusId.getOrElse(""), u.lastname, u.firstname, lastModified) }
      .result
      .map(_.map { case (campusId, lastname, firstname, at) => Applicant(campusId, lastname, firstname, at.dateTime) })

  protected override def shouldUpdate(existing: LabworkApplicationDb, toUpdate: LabworkApplicationDb): Boolean = {
    existing.applicant == toUpdate.applicant && existing.labwork == toUpdate.labwork
  }

  protected override def existsQuery(
      entity: LabworkApplicationDb
  ): Query[LabworkApplicationTable, LabworkApplicationDb, Seq] = {
    filterBy(List(userFilter(entity.applicant), labworkFilter(entity.labwork)))
  }

  protected override def toUniqueEntity(
      query: Query[LabworkApplicationTable, LabworkApplicationDb, Seq]
  ): Future[Seq[LabworkApplication]] =
    db.run(
      query
        .joinLeft(lappFriendQuery)
        .on(_.id === _.labworkApplication)
        .map { case (a, f) => (a, f.map(_.user)) }
        .result
        .map(
          _.groupMap(_._1)(_._2)
            .map { case (a, friends) => a.copy(friends = friends.flatten.toSet).toUniqueEntity }
            .toSeq
        )
    )

  protected override val databaseExpander: Option[DatabaseExpander[LabworkApplicationDb]] = Some(
    new DatabaseExpander[LabworkApplicationDb] {

      override def expandCreationOf(entity: LabworkApplicationDb) =
        lappFriendQuery ++= entity.friends.map(LabworkApplicationFriend(entity.id, _))

      override def expandDeleteOf(entity: LabworkApplicationDb) =
        lappFriendQuery.filter(_.labworkApplication === entity.id).delete
    }
  )

  protected override def rejection(entity: LabworkApplicationDb): Option[Throwable] =
    Option.when(entity.friends.contains(entity.applicant))(
      new Throwable(s"user with id ${entity.applicant} can't be an applicant and friend for this own application")
    )
}

final class LabworkApplicationDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext)
    extends LabworkApplicationDao
