package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.DBResult
import dao.helper.JsonSql
import dao.helper.TableFilter
import dao.helper.TableFilter.abbreviationFilter
import dao.helper.TableFilter.idFilter
import dao.UserDao.systemIdFilter
import database.helper.LdapUserStatus
import database.helper.LdapUserStatus._
import database.DegreeDb
import database.UserDb
import database.UserTable
import models._
import models.helper._
import slick.dbio.Effect
import slick.jdbc.PostgresProfile.api._
import slick.sql.SqlAction

object UserDao extends TableFilter[UserTable] {
  def enrollmentFilter(enrollment: UUID): TableFilterPredicate =
    _.enrollment.map(_ === enrollment).getOrElse(false)

  def firstnameFilter(firstname: String): TableFilterPredicate =
    _.firstname.toLowerCase.like(s"%${firstname.toLowerCase}%")

  def lastnameFilter(lastname: String): TableFilterPredicate =
    _.lastname.toLowerCase.like(s"%${lastname.toLowerCase}%")

  def systemIdFilter(systemId: String): TableFilterPredicate =
    _.systemId.toLowerCase === systemId.toLowerCase

  def statusFilter(status: LdapUserStatus): TableFilterPredicate = _.status === status.label

  /** `json_agg` over rows is notably cheaper than `json_build_object` for lists of thousands of people. */
  private[dao] val validPeople =
    """select coalesce(json_agg(p), '[]') from (
      |  select u."ID" "id", u."SYSTEM_ID" "systemId", u."LASTNAME" "lastname", u."FIRSTNAME" "firstname"
      |  from "USERS" u where u."INVALIDATED" is null""".stripMargin
}

trait UserDao extends AbstractDao[UserTable, UserDb, User] {

  override val tableQuery: TableQuery[UserTable] = TableQuery[UserTable]

  def degreeDao: DegreeDao

  def authorityDao: AuthorityDao

  def labworkApplicationDao: LabworkApplicationDao

  def getBySystemId(systemId: String, atomic: Boolean): Future[Option[User]]

  def userId(systemId: String): SqlAction[Option[UUID], NoStream, Effect.Read]

  def buddyResult(
      requesterId: UUID,
      requesteeSystemId: String,
      labwork: UUID
  ): Future[BuddyResult]

  def makeUserModel(
      systemId: String,
      campusId: String,
      lastname: String,
      firstname: String,
      email: String,
      status: String,
      registrationId: Option[String],
      enrollment: Option[String]
  ): Future[UserDb]

  def createOrUpdateWithBasicAuthority(user: UserDb): Future[DBResult[UserDb]]

  def createOrUpdateWithBasicAuthority(
      systemId: String,
      campusId: String,
      lastname: String,
      firstname: String,
      email: String,
      status: String,
      registrationId: Option[String],
      enrollment: Option[String]
  ): Future[DBResult[UserDb]]

  /** Campus ids are compared case-insensitively. */
  def getByCampusIds(campusIds: Seq[String]): Future[Seq[User]]

  def studentsByLastname(lastnames: Seq[String]): Future[Seq[User]]

  /** Every user with all attributes lwm-ui displays or filters by. `enrollment` is the label of the degree. */
  def overview(): Future[RawJson]

  /** Names and ids to choose from, limited to the given statuses and degree, if any. */
  def people(status: Seq[LdapUserStatus], degree: Option[UUID]): Future[RawJson]

  /** Names and ids of the students who ever applied for a labwork of the courses. */
  def studentsOf(courses: Seq[UUID]): Future[RawJson]

  /** System ids of the students of a degree. Other students see them, so nothing else is included. */
  def buddies(degree: UUID): Future[RawJson]
}

final class UserDaoImpl @Inject() (
    val db: Database,
    val authorityDao: AuthorityDao,
    val degreeDao: DegreeDao,
    val labworkApplicationDao: LabworkApplicationDao,
    implicit val executionContext: ExecutionContext
) extends UserDao {

  import UserDao.statusFilter
  import UserDao.validPeople

  def getByCampusIds(campusIds: Seq[String]): Future[Seq[User]] =
    toUniqueEntity(filterValidOnly(_.campusId.toLowerCase.inSet(campusIds.map(_.toLowerCase).toSet)))

  def studentsByLastname(lastnames: Seq[String]): Future[Seq[User]] =
    toUniqueEntity(filterBy(List(statusFilter(StudentStatus), _.lastname.inSet(lastnames.toSet))))

  def overview(): Future[RawJson] = {
    import JsonSql._

    db.run(sql"""
      select coalesce(json_agg(p), '[]') from (
        select u."ID" "id", u."SYSTEM_ID" "systemId", u."CAMPUS_ID" "campusId", u."LASTNAME" "lastname",
          u."FIRSTNAME" "firstname", u."EMAIL" "email", u."REGISTRATION_ID" "registrationId", d."LABEL" "enrollment"
        from "USERS" u left join "DEGREES" d on d."ID" = u."ENROLLMENT"
        where u."INVALIDATED" is null
      ) p
    """.as[RawJson].head)
  }

  def people(status: Seq[LdapUserStatus], degree: Option[UUID]): Future[RawJson] = {
    import JsonSql._
    import database.LwmPostgresProfile.api._

    val labels = Option.when(status.nonEmpty)(status.map(_.label))

    db.run(sql"""
      #$validPeople and ($labels::text[] is null or u."STATUS" = any($labels))
        and ($degree::uuid is null or u."ENROLLMENT" = $degree)
      ) p
    """.as[RawJson].head)
  }

  def studentsOf(courses: Seq[UUID]): Future[RawJson] = {
    import JsonSql._
    import database.LwmPostgresProfile.api._

    db.run(sql"""
      #$validPeople and u."STATUS" = ${StudentStatus.label} and u."ID" in (
          select a."APPLICANT" from "LABWORKAPPLICATIONS" a join "LABWORK" l on l."ID" = a."LABWORK"
          where l."COURSE" = any($courses)
        )
      ) p
    """.as[RawJson].head)
  }

  def buddies(degree: UUID): Future[RawJson] = {
    import JsonSql._

    db.run(sql"""
      select coalesce(json_agg(p), '[]') from (
        select "ID" "id", "SYSTEM_ID" "systemId" from "USERS"
        where "STATUS" = ${StudentStatus.label} and "ENROLLMENT" = $degree and "INVALIDATED" is null
      ) p
    """.as[RawJson].head)
  }

  def getBySystemId(systemId: String, atomic: Boolean): Future[Option[User]] =
    getByQuery(bySystemId(systemId), atomic).map(_.headOption)

  def userId(systemId: String): SqlAction[Option[UUID], NoStream, Effect.Read] =
    bySystemId(systemId).map(_.id).result.headOption

  // System ids are not unique. The same user has to be found every time.
  private def bySystemId(systemId: String) =
    filterValidOnly(systemIdFilter(systemId))
      .sortBy(u => ((u.systemId === systemId).desc, u.id))
      .take(1)

  def makeUserModel(
      systemId: String,
      campusId: String,
      lastname: String,
      firstname: String,
      email: String,
      status: String,
      registrationId: Option[String],
      enrollment: Option[String]
  ): Future[UserDb] = {
    def createDegree(abbrev: String): Future[Degree] =
      degreeDao.create(DegreeDb("", abbrev)).map(_.toUniqueEntity)

    for {
      status      <- Future.fromTry(LdapUserStatus(status))
      maybeDegree <- status match {
        case StudentStatus if enrollment.isDefined && registrationId.isDefined =>
          val degreeAbbrev = enrollment.get
          for {
            maybeDegree <- degreeDao.getSingleWhere(
              abbreviationFilter(degreeAbbrev).apply
            )
            degree <- maybeDegree.fold(createDegree(degreeAbbrev))(
              Future.successful
            )
          } yield Some(degree.id)
        case EmployeeStatus | LecturerStatus =>
          Future.successful(Option.empty[UUID])
        case _ =>
          Future.failed(
            new Throwable(
              s"user with $status label must have a associated registration-id and degree abbreviation, but was $registrationId and $enrollment"
            )
          )
      }
      user = UserDb(
        systemId,
        campusId,
        lastname,
        firstname,
        email,
        status,
        registrationId,
        maybeDegree
      )
    } yield user
  }

  def createOrUpdateWithBasicAuthority(
      user: UserDb
  ): Future[DBResult[UserDb]] = {
    val result = for {
      existing        <- userId(user.systemId)
      createOrUpdated <- existing match {
        case Some(_) =>
          updateQuery(user).map(u => DBResult.Updated(u))
        case None =>
          createWithBasicAuthorityQuery(user).map(t => DBResult.Created(t._1))
      }
    } yield createOrUpdated

    db.run(result)
  }

  def createOrUpdateWithBasicAuthority(
      systemId: String,
      campusId: String,
      lastname: String,
      firstname: String,
      email: String,
      status: String,
      registrationId: Option[String],
      enrollment: Option[String]
  ): Future[DBResult[UserDb]] = {
    for {
      user <- makeUserModel(
        systemId,
        campusId,
        lastname,
        firstname,
        email,
        status,
        registrationId,
        enrollment
      )
      res <- createOrUpdateWithBasicAuthority(user)
    } yield res
  }

  def createWithBasicAuthorityQuery(user: UserDb) = {
    (for {
      createdUser <- createQuery(user) // 1
      baseAuth    <- authorityDao.createBasicAuthorityFor(user)
    } yield (createdUser, baseAuth)).transactionally
  }

  def buddyResult(
      requesterId: UUID,
      requesteeSystemId: String,
      labwork: UUID
  ): Future[BuddyResult] = {
    val requesteeSystemIdFilter = systemIdFilter(requesteeSystemId)
    val requesterIdFilter       = idFilter(requesterId)

    val buddy = for {
      requestee <- filterBy(List(requesteeSystemIdFilter))
      requester <- filterBy(List(requesterIdFilter))
      sameDegree = requestee.enrollment === requester.enrollment
    } yield (requestee, sameDegree.getOrElse(false))

    val friends = for {
      b       <- buddy
      friends <- labworkApplicationDao.friendsOf(b._1.id, labwork)
    } yield friends

    val action = for {
      b <- buddy.result
      f <- friends.result
    } yield {
      val optRequestee  = b.headOption.map(_._1.toUniqueEntity)
      val optSameDegree = b.map(_._2).reduceOption(_ && _)
      val friends       = f.exists(_.id == requesterId)

      (optRequestee, optSameDegree) match {
        case (Some(requestee), Some(sameDegree)) =>
          if (sameDegree)
            if (friends) Allowed(requestee) else Almost(requestee)
          else
            Denied(requestee)
        case _ => NotExisting(requesteeSystemId)
      }
    }

    db.run(action)
  }

  protected override def shouldUpdate(
      existing: UserDb,
      toUpdate: UserDb
  ): Boolean = {
    existing.systemId == toUpdate.systemId
  }

  protected override def existsQuery(
      entity: UserDb
  ): Query[UserTable, UserDb, Seq] = {
    filterBy(List(systemIdFilter(entity.systemId)))
  }

  protected override def toUniqueEntity(
      query: Query[UserTable, UserDb, Seq]
  ): Future[Seq[User]] = {
    db.run(query.result.map(_.map(_.toUniqueEntity)))
  }

  protected override def toAtomic(
      query: Query[UserTable, UserDb, Seq]
  ): Future[Seq[User]] = {
    db.run(
      query
        .joinLeft(degreeDao.tableQuery)
        .on(_.enrollment === _.id)
        .result
        .map(_.map {
          case (s, Some(d)) =>
            StudentAtom(
              s.systemId,
              s.campusId,
              s.lastname,
              s.firstname,
              s.email,
              s.registrationId.head,
              d.toUniqueEntity,
              s.id
            )
          case (dbUser, None) => dbUser.toUniqueEntity
        })
    )
  }
}
