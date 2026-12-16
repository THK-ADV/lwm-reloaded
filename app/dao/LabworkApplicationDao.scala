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
       |  select coalesce(json_agg(json_build_object('id', b."ID", 'systemId', b."SYSTEM_ID")), '[]')
       |  from "LABWORKAPPLICATION_FRIEND" f join "USERS" b on b."ID" = f."FRIEND"
       |  where f."LABWORKAPPLICATION" = a."ID"
       |)""".stripMargin
}

trait LabworkApplicationDao extends AbstractDao[LabworkApplicationTable, LabworkApplicationDb, LabworkApplicationLike] {

  import dao.helper.TableFilter.labworkFilter
  import dao.helper.TableFilter.userFilter

  type LabworkApplicationDependencies = (
      LabworkApplicationDb,
      Seq[((LabworkApplicationDb, LabworkDb, UserDb, (CourseDb, DegreeDb, SemesterDb, UserDb)), Option[UserDb])]
  )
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
    write(application, course)(updateQuery)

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

    transaction(LabworkScope.lock(application.labwork, course) >> action(application) >> json)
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
      .map { case (u, lastModified) => (u.systemId, u.lastname, u.firstname, lastModified) }
      .result
      .map(_.map { case (systemId, lastname, firstname, at) => Applicant(systemId, lastname, firstname, at.dateTime) })

  protected override def shouldUpdate(existing: LabworkApplicationDb, toUpdate: LabworkApplicationDb): Boolean = {
    existing.applicant == toUpdate.applicant && existing.labwork == toUpdate.labwork
  }

  protected override def existsQuery(
      entity: LabworkApplicationDb
  ): Query[LabworkApplicationTable, LabworkApplicationDb, Seq] = {
    filterBy(List(userFilter(entity.applicant), labworkFilter(entity.labwork)))
  }

  protected override def toAtomic(
      query: Query[LabworkApplicationTable, LabworkApplicationDb, Seq]
  ): Future[Seq[LabworkApplicationLike]] =
    joinDependencies(query) {
      case (labworkApplication, dependencies) =>
        val ((lapp, lab, applicant, (course, degree, semester, lecturer)), _) =
          dependencies.find(_._1._1.id == labworkApplication.id).get
        val friends     = dependencies.flatMap(_._2.map(_.toUniqueEntity))
        val labworkAtom = {
          val courseAtom = CourseAtom(
            course.label,
            course.description,
            course.abbreviation,
            lecturer.toUniqueEntity,
            course.semesterIndex,
            course.id
          )
          LabworkAtom(
            lab.label,
            lab.description,
            semester.toUniqueEntity,
            courseAtom,
            degree.toUniqueEntity,
            lab.subscribable,
            lab.published,
            lab.id
          )
        }

        LabworkApplicationAtom(
          labworkAtom,
          applicant.toUniqueEntity,
          friends.toSet,
          lapp.lastModified.dateTime,
          lapp.id
        )
    }

  protected override def toUniqueEntity(
      query: Query[LabworkApplicationTable, LabworkApplicationDb, Seq]
  ): Future[Seq[LabworkApplicationLike]] =
    joinDependencies(query) {
      case (lapp, dependencies) =>
        val friends = dependencies.flatMap(_._2.map(_.id))
        LabworkApplication(lapp.labwork, lapp.applicant, friends.toSet, lapp.lastModified.dateTime, lapp.id)
    }

  private def joinDependencies(
      query: Query[LabworkApplicationTable, LabworkApplicationDb, Seq]
  )(build: LabworkApplicationDependencies => LabworkApplicationLike) = {
    val mandatory = for {
      q   <- query
      l   <- q.labworkFk
      a   <- q.userFk
      c   <- l.courseFk
      d   <- l.degreeFk
      s   <- l.semesterFk
      lec <- c.userFk
    } yield (q, l, a, (c, d, s, lec))

    db.run(
      mandatory
        .joinLeft(lappFriendQuery)
        .on(_._1.id === _.labworkApplication)
        .joinLeft(TableQuery[UserTable])
        .on(_._2.map(_.user) === _.id)
        .map {
          case (((lapp, lab, a, (c, d, s, lec)), _), friend) => ((lapp, lab, a, (c, d, s, lec)), friend)
        }
        .result
        .map(
          _.groupBy(_._1._1)
            .map {
              case (labworkApplication, dependencies) => build(labworkApplication, dependencies)
            }
            .toSeq
        )
    )
  }

  protected override val databaseExpander: Option[DatabaseExpander[LabworkApplicationDb]] = Some(
    new DatabaseExpander[LabworkApplicationDb] {
      override def expandCreationOf[X <: Effect](
          entities: LabworkApplicationDb*
      ): jdbc.PostgresProfile.api.DBIOAction[Seq[
        LabworkApplicationDb
      ], jdbc.PostgresProfile.api.NoStream, Effect.Write & Any] = {
        val friends = entities.flatMap(l => l.friends.map(f => LabworkApplicationFriend(l.id, f)))

        for {
          _ <- lappFriendQuery ++= friends
        } yield entities
      }

      override def expandDeleteOf(entity: LabworkApplicationDb) =
        for {
          _ <- lappFriendQuery.filter(_.labworkApplication === entity.id).delete
        } yield entity

      override def expandUpdateOf(entity: LabworkApplicationDb) = {
        for {
          d <- expandDeleteOf(entity)
          c <- expandCreationOf(d)
        } yield c.head
      }
    }
  )

  protected override val schemas: List[PostgresProfile.DDL] = List(
    tableQuery.schema,
    lappFriendQuery.schema
  )

  override def createQuery(entity: LabworkApplicationDb) = { // TODO this is business logic, which normally belongs to a service class
    if (entity.friends.contains(entity.applicant))
      DBIO.failed(
        new Throwable(s"user with id ${entity.applicant} can't be an applicant and friend for this own application")
      )
    else
      super.createQuery(entity)
  }
}

final class LabworkApplicationDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext)
    extends LabworkApplicationDao
