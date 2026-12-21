package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql
import dao.helper.TableFilter
import dao.helper.TableFilter.idFilter
import database.helper.UserStatus
import database.helper.UserStatus._
import database.UserDb
import database.UserTable
import keycloakapi.KeycloakUser
import models._
import models.helper._
import slick.jdbc.PostgresProfile.api._

object UserDao extends TableFilter[UserTable] {
  private[dao] val staffStatuses = s"('${EmployeeStatus.label}', '${LecturerStatus.label}')"

  def enrollmentFilter(enrollment: UUID): TableFilterPredicate =
    _.enrollment.map(_ === enrollment).getOrElse(false)

  def lastnameFilter(lastname: String): TableFilterPredicate =
    _.lastname.toLowerCase.like(s"%${lastname.toLowerCase}%")

  def campusIdFilter(campusId: String): TableFilterPredicate =
    _.campusId.map(_.toLowerCase === campusId.trim.toLowerCase(java.util.Locale.ROOT)).getOrElse(false)

  def statusFilter(status: UserStatus): TableFilterPredicate = _.status === status.label

  /** `json_agg` over rows is notably cheaper than `json_build_object` for lists of thousands of people. */
  private[dao] val validPeople =
    """select coalesce(json_agg(p), '[]') from (
      |  select u."ID" "id", coalesce(u."CAMPUS_ID", '???') "campusId", u."LASTNAME" "lastname", u."FIRSTNAME" "firstname"
      |  from "USERS" u where u."INVALIDATED" is null""".stripMargin
}

trait UserDao extends AbstractDao[UserTable, UserDb, User] {

  override val tableQuery: TableQuery[UserTable] = TableQuery[UserTable]

  def degreeDao: DegreeDao

  def authorityDao: AuthorityDao

  def labworkApplicationDao: LabworkApplicationDao

  def buddyResult(
      requesterId: UUID,
      requesteeCampusId: String,
      labwork: UUID
  ): Future[BuddyResult]

  private[dao] def makeUserModel(profile: KeycloakUser): Future[UserDb]

  def login(profile: KeycloakUser): Future[(User, RawJson)]

  def syncAccounts(): Future[Seq[(UUID, String)]]

  def createOrUpdateWithBasicAuthority(user: UserDb, expectedId: Option[UUID] = None): Future[UserDb]

  /** Campus ids are compared case-insensitively. */
  def getByCampusIds(campusIds: Seq[String]): Future[Seq[User]]

  def studentsByLastname(lastnames: Seq[String]): Future[Seq[User]]

  /** Every user with all attributes lwm-ui displays or filters by. `enrollment` is the label of the degree. */
  def overview(): Future[RawJson]

  /** Names and ids to choose from, limited to the given statuses and degree, if any. */
  def people(status: Seq[UserStatus], degree: Option[UUID]): Future[RawJson]

  /** Names and ids of the students with active applications for a labwork of the courses. */
  def studentsOf(courses: Seq[UUID], currentOnly: Boolean): Future[RawJson]

  /** Other students only see the UUID and CampusID of eligible partners. */
  def buddies(degree: UUID, student: Option[UUID]): Future[RawJson]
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

  def getByCampusIds(campusIds: Seq[String]): Future[Seq[User]] = {
    val ids = campusIds.iterator.map(_.trim.toLowerCase(java.util.Locale.ROOT)).filter(UserDb.hasCampusId).toSet
    toUniqueEntity(filterValidOnly(tableQuery.filter(_.campusId.map(_.toLowerCase.inSet(ids)))))
  }

  def studentsByLastname(lastnames: Seq[String]): Future[Seq[User]] =
    toUniqueEntity(filterBy(List(statusFilter(StudentStatus), _.lastname.inSet(lastnames.toSet))))

  def overview(): Future[RawJson] = {
    import JsonSql._

    db.run(sql"""
      select coalesce(json_agg(p), '[]') from (
        select u."ID" "id", coalesce(u."CAMPUS_ID", ${UserDb.MissingCampusId}) "campusId",
          u."LASTNAME" "lastname", u."FIRSTNAME" "firstname", u."EMAIL" "email",
          u."REGISTRATION_ID" "registrationId", d."LABEL" "enrollment"
        from "USERS" u left join "DEGREES" d on d."ID" = u."ENROLLMENT"
        where u."INVALIDATED" is null
      ) p
    """.as[RawJson].head)
  }

  def people(status: Seq[UserStatus], degree: Option[UUID]): Future[RawJson] = {
    import JsonSql._
    import database.LwmPostgresProfile.api._

    val labels = Option.when(status.nonEmpty)(status.map(_.label))

    db.run(sql"""
      #$validPeople and ($labels::text[] is null or u."STATUS" = any($labels))
        and ($degree::uuid is null or u."ENROLLMENT" = $degree)
      ) p
    """.as[RawJson].head)
  }

  def studentsOf(courses: Seq[UUID], currentOnly: Boolean): Future[RawJson] = {
    import JsonSql._
    import database.LwmPostgresProfile.api._

    db.run(sql"""
      #$validPeople and u."STATUS" = ${StudentStatus.label} and u."ID" in (
          select a."APPLICANT" from "LABWORKAPPLICATIONS" a join "LABWORK" l on l."ID" = a."LABWORK"
          where l."COURSE" = any($courses) and a."INVALIDATED" is null and l."INVALIDATED" is null
            and (not $currentOnly or l."SEMESTER" in (
              select "ID" from "SEMESTERS" where "INVALIDATED" is null
                and ${java.sql.Date.valueOf(java.time.LocalDate.now)} between "START" and "END"
            ))
        )
      ) p
    """.as[RawJson].head)
  }

  def buddies(degree: UUID, student: Option[UUID]): Future[RawJson] = {
    import JsonSql._

    db.run(sql"""
      select coalesce(json_agg(p), '[]') from (
        select "ID" "id", "CAMPUS_ID" "campusId" from "USERS"
        where "STATUS" = ${StudentStatus.label} and "ENROLLMENT" = $degree and "INVALIDATED" is null
          and "CAMPUS_ID" not in ('', '???')
          and ($student::uuid is null or exists (
            select from "USERS" where "ID" = $student and "ENROLLMENT" = $degree and "INVALIDATED" is null
          ))
      ) p
    """.as[RawJson].head)
  }

  def syncAccounts(): Future[Seq[(UUID, String)]] =
    db.run(tableQuery.filter(u => u.isValid && u.campusId.isDefined).map(u => (u.id, u.campusId.get)).result)

  def login(profile: KeycloakUser): Future[(User, RawJson)] =
    makeUserModel(profile).flatMap { user =>
      val action = for {
        stored <- upsert(user, None)
        grants <- authorityDao.loginAuthorities(stored.id)
      } yield (stored.toUniqueEntity, grants)
      db.run(action.transactionally)
    }

  private[dao] def makeUserModel(profile: KeycloakUser): Future[UserDb] =
    if (profile.status == StudentStatus) degreeDao.campusDegrees().map(profile.toUserDb)
    else Future.successful(profile.toUserDb(Map.empty))

  private val accounts =
    Compiled((id: Rep[String]) => tableQuery.filter(_.campusId.toLowerCase === id).take(2).forUpdate)

  private val profileFields = Compiled((id: Rep[UUID]) =>
    tableQuery
      .filter(_.id === id)
      .map(u => (u.lastname, u.firstname, u.email, u.status, u.registrationId, u.enrollment, u.lastModified))
  )

  def createOrUpdateWithBasicAuthority(user: UserDb, expectedId: Option[UUID]): Future[UserDb] =
    db.run(upsert(user, expectedId).transactionally)

  /**
   * Serialize simultaneous first logins even when there is no user row to lock yet. A targeted admin sync
   * must still refer to the same account by the time the profile arrives.
   */
  private def upsert(user: UserDb, expectedId: Option[UUID]): DBIO[UserDb] = {
    val campusId = user.campusId.toLowerCase(java.util.Locale.ROOT)
    require(UserDb.hasCampusId(campusId), "missing CampusID")
    for {
      _      <- sql"""select pg_advisory_xact_lock(hashtextextended($campusId, 0))""".as[Unit]
      rows   <- accounts(campusId).result
      result <- rows match {
        case Seq(existing) if existing.invalidated.isDefined      => DBIO.failed(AuthorityDao.InvalidatedUser)
        case Seq(existing) if expectedId.forall(_ == existing.id) => updateProfile(existing, user)
        case Seq() if expectedId.isEmpty                          => register(user)
        case _                                                    => DBIO.failed(AuthorityDao.AmbiguousUser)
      }
    } yield result
  }

  private def register(user: UserDb): DBIO[UserDb] =
    for {
      _ <- tableQuery += user
      _ <- authorityDao.createBasicAuthorityFor(user)
    } yield user

  private def updateProfile(existing: UserDb, user: UserDb): DBIO[UserDb] = {
    // Historical examination exports still read the number from the account after a move to staff.
    val updated = user.copy(
      id = existing.id,
      campusId = existing.campusId,
      registrationId = if (user.status.isStaff) existing.registrationId else user.registrationId
    )
    val unchanged = updated.copy(lastModified = existing.lastModified) == existing
    for {
      _ <-
        if (unchanged) DBIO.unit
        else
          profileFields(existing.id)
            .update(
              (
                user.lastname,
                user.firstname,
                user.email,
                user.status.label,
                updated.registrationId,
                user.enrollment,
                user.lastModified
              )
            )
      _ <- authorityDao.syncBasicAuthority(updated)
    } yield if (unchanged) existing else updated
  }

  def buddyResult(
      requesterId: UUID,
      requesteeCampusId: String,
      labwork: UUID
  ): Future[BuddyResult] = {
    val campusId = requesteeCampusId.trim.toLowerCase(java.util.Locale.ROOT)
    if (!UserDb.hasCampusId(campusId)) return Future.successful(NotExisting(requesteeCampusId))

    val candidates = for {
      requester <- filterValidOnly(idFilter(requesterId))
      partner   <- tableQuery.filter(_.campusId.toLowerCase === campusId)
      sameDegree = partner.enrollment === requester.enrollment
      mutual     = labworkApplicationDao.friendsOf(partner.id, labwork).filter(_.id === requesterId).exists
    } yield (partner, sameDegree.getOrElse(false), mutual)

    db.run(candidates.take(2).result).map {
      case Seq((partner, sameDegree, mutual)) if partner.invalidated.isEmpty && partner.status == StudentStatus =>
        if (!sameDegree) Denied(partner.toUniqueEntity)
        else if (mutual) Allowed(partner.toUniqueEntity)
        else Almost(partner.toUniqueEntity)
      case _ => NotExisting(requesteeCampusId)
    }
  }

  protected override def shouldUpdate(
      existing: UserDb,
      toUpdate: UserDb
  ): Boolean = {
    existing.campusId.equalsIgnoreCase(toUpdate.campusId)
  }

  protected override def existsQuery(
      entity: UserDb
  ): Query[UserTable, UserDb, Seq] = {
    filterBy(List(UserDao.campusIdFilter(entity.campusId)))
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
          case (s, Some(d)) if s.status == StudentStatus =>
            StudentAtom(
              s.campusId,
              s.lastname,
              s.firstname,
              s.email,
              s.registrationId.head,
              d.toUniqueEntity,
              s.id
            )
          case (dbUser, _) => dbUser.toUniqueEntity
        })
    )
  }
}
