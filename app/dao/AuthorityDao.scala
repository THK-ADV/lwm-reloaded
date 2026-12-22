package dao

import java.sql.Timestamp
import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql
import dao.helper.TableFilter
import database._
import database.helper.UserStatus.StudentStatus
import models._
import security.CurrentUser
import security.Grant
import security.LWMRole._
import slick.jdbc.PostgresProfile.api._

object AuthorityDao extends TableFilter[AuthorityTable] {

  def courseFilter(course: UUID): TableFilterPredicate = _.course.map(_ === course).getOrElse(false)

  def roleFilter(role: UUID): TableFilterPredicate = _.role === role

  /** What lwm-ui needs to know about an authority. Basic roles have no course. */
  private def authorityJson(course: String) =
    s"""json_strip_nulls(json_build_object('id', a."ID", 'user', ${JsonSql.person("u")},
       |  'role', json_build_object('label', r."LABEL"),
       |  'course', case when c."ID" is not null then $course end))""".stripMargin

  private val courseAuthorityJson = authorityJson(
    """json_build_object('id', c."ID", 'abbreviation', c."ABBREVIATION")"""
  )

  /** The navigation tells courses with the same abbreviation apart by their lecturer's last name. */
  private val ownAuthorityJson = authorityJson(
    """json_build_object('id', c."ID", 'abbreviation', c."ABBREVIATION",
      |  'lecturerLastname', (select l."LASTNAME" from "USERS" l where l."ID" = c."LECTURER"))""".stripMargin
  )

  sealed abstract class AccountDenied(message: String) extends Exception(message)
  case object InvalidatedUser                          extends AccountDenied("user account is inactive")
  case object AmbiguousUser                            extends AccountDenied("ambiguous CampusID")

  case object MissingAccess extends AccountDenied("no active basic role")

  // Older installations can contain basic roles assigned through a course. Ignore them on every read.
  private val activeGrants =
    """"AUTHORITIES" a join "ROLES" r on r."ID" = a."ROLE"
      |  and a."INVALIDATED" is null and r."INVALIDATED" is null""".stripMargin

  private val courseLabels = courseRelated.map(_.label).mkString("'", "', '", "'")
  private val validScope   =
    s"""((a."COURSE" is null and r."LABEL" in ('${Admin.label}', '${EmployeeRole.label}', '${StudentRole.label}'))
       |  or (a."COURSE" is not null and r."LABEL" in ($courseLabels)))""".stripMargin

  private[dao] val validGrants = s"$activeGrants and $validScope"

  // Legacy sync could change STATUS without replacing the old basic role.
  private val matchesStatus =
    s"""(r."LABEL" <> '${EmployeeRole.label}' or u."STATUS" in ${UserDao.staffStatuses})
       |and (r."LABEL" <> '${StudentRole.label}' or u."STATUS" = '${StudentStatus.label}')""".stripMargin

  private val validAuthorities =
    s"""from $validGrants
       |join "USERS" u on u."ID" = a."USER"
       |left join "COURSES" c on c."ID" = a."COURSE"
       |where u."INVALIDATED" is null and $matchesStatus""".stripMargin
}

trait AuthorityDao extends AbstractDao[AuthorityTable, AuthorityDb, Authority] {

  import AuthorityDao._
  import dao.helper.TableFilter.userFilter

  override val tableQuery: TableQuery[AuthorityTable] = TableQuery[AuthorityTable]

  protected def roleDao: RoleDao

  def createBasicAuthorityFor(user: UserDb): DBIO[AuthorityDb] = {
    import JsonSql._
    val id    = UUID.randomUUID
    val label = roleDao.roleOf(user.status).label
    sql"""
      insert into "AUTHORITIES" ("ID", "USER", "ROLE", "LAST_MODIFIED")
      select $id, ${user.id}, r."ID", now() from "ROLES" r
      where r."LABEL" = $label and r."INVALIDATED" is null and not exists (
        select from "AUTHORITIES" a where a."USER" = ${user.id} and a."ROLE" = r."ID" and a."INVALIDATED" is null
      )
      returning "ROLE", "LAST_MODIFIED"
    """.as[(UUID, Timestamp)].headOption.map {
      case Some((role, modified)) => AuthorityDb(user.id, role, lastModified = modified, id = id)
      case None                   => throw new IllegalStateException(s"Missing or duplicate basic role for user ${user.id}")
    }
  }

  def deleteFromCourse(course: UUID, id: UUID): Future[AuthorityDb] = {
    val query = for {
      q <- tableQuery if q.isValid && q.id === id && courseFilter(course)(q)
      r <- q.roleFk if RoleDao.courseRelated(r)
    } yield q

    val action = query.forUpdate.result.headOption.flatMap {
      case Some(authority) => deleteHardQuery(id).map(_ => authority)
      case None            =>
        DBIO.failed(
          new Throwable(
            s"$id is not an authority of the course, or its user has to remain with at least one basic role, namely ${StudentRole.label} or ${EmployeeRole.label}"
          )
        )
    }
    db.run(action.transactionally)
  }

  def createAssociatedAuthorities(course: CourseDb) = {
    (for {
      courseManager <- roleDao.byRoleLabelQuery(CourseManager.label) if courseManager.isDefined
      courseManagerAuth = AuthorityDb(course.lecturer, courseManager.head.id, Some(course.id))
      created <- createQuery(courseManagerAuth)
    } yield created).transactionally
  }

  /** Moves the course manager grant of a replaced lecturer to the new one, without duplicating an existing grant. */
  def transferCourseManagerQuery(course: UUID, from: UUID, to: UUID): DBIO[Unit] = {
    import JsonSql._
    val label = CourseManager.label
    val id    = UUID.randomUUID
    DBIO.seq(
      sqlu"""
        delete from "AUTHORITIES" a using "ROLES" r
        where a."ROLE" = r."ID" and r."LABEL" = $label
          and a."COURSE" = $course and a."USER" = $from and a."INVALIDATED" is null
      """,
      sqlu"""
        insert into "AUTHORITIES" ("ID", "USER", "ROLE", "COURSE", "LAST_MODIFIED")
        select $id, $to, r."ID", $course, now() from "ROLES" r
        where r."LABEL" = $label and r."INVALIDATED" is null and not exists (
          select from "AUTHORITIES" a
          where a."USER" = $to and a."ROLE" = r."ID" and a."COURSE" = $course and a."INVALIDATED" is null
        )
      """
    )
  }

  /** Only replace an existing active basic grant. Never restore revoked access or touch admin and course roles. */
  def syncBasicAuthority(user: UserDb): DBIO[Int] = {
    import JsonSql._
    val label = roleDao.roleOf(user.status).label
    // Keep an already matching grant first. Retire extra legacy grants without reactivating revoked ones.
    sqlu"""
      with basic as (
        select a."ID", r."LABEL", row_number() over (order by (r."LABEL" = $label) desc, a."ID") as pos
        from "AUTHORITIES" a join "ROLES" r on r."ID" = a."ROLE"
        where a."USER" = ${user.id} and a."COURSE" is null and a."INVALIDATED" is null
          and r."INVALIDATED" is null and r."LABEL" in (${StudentRole.label}, ${EmployeeRole.label})
      )
      update "AUTHORITIES" a set "LAST_MODIFIED" = now(),
        "ROLE" = case when b.pos = 1 then
          (select "ID" from "ROLES" where "LABEL" = $label and "INVALIDATED" is null) else a."ROLE" end,
        "INVALIDATED" = case when b.pos > 1 then now() end
      from basic b where a."ID" = b."ID" and (b.pos > 1 or b."LABEL" <> $label)
    """
  }

  /** validScope permits only student, employee or admin without a course, just like GET /authorities. */
  private[dao] def loginAuthorities(user: UUID): DBIO[RawJson] = {
    import JsonSql._
    import database.LwmPostgresProfile.api._
    sql"""
      select json_agg(#$ownAuthorityJson) #$validAuthorities and a."USER" = $user
      having bool_or(a."COURSE" is null)
    """.as[RawJson].headOption.map(_.getOrElse(throw MissingAccess))
  }

  /** Only a missing CampusID can register. Never select one of several accounts by its privileges. */
  def currentUser(campusId: String): Future[Option[CurrentUser]] = {
    import JsonSql._
    import database.LwmPostgresProfile.api._

    val query = sql"""
      select u."ID", u."INVALIDATED" is null, u."STATUS" in #${UserDao.staffStatuses},
        case when #$validScope and #$matchesStatus then r."LABEL" end, a."COURSE"
      from "USERS" u
      left join (#$activeGrants) on a."USER" = u."ID"
      where lower(u."CAMPUS_ID") = lower($campusId)
    """.as[(UUID, Boolean, Boolean, Option[String], Option[UUID])]

    db.run(query).map { rows =>
      rows.headOption.map {
        case (id, _, _, _, _) if rows.exists(_._1 != id) => throw AmbiguousUser
        case (_, false, _, _, _)                         => throw InvalidatedUser
        case (id, _, staff, _, _)                        =>
          CurrentUser(id, rows.collect { case (_, _, _, Some(role), course) => Grant(role, course) }, staff)
      }
    }
  }

  def ofUser(user: UUID): Future[RawJson] = {
    import JsonSql._
    import database.LwmPostgresProfile.api._

    db.run(sql"""
      select coalesce(json_agg(#$ownAuthorityJson), '[]') #$validAuthorities and a."USER" = $user
    """.as[RawJson].head)
  }

  def ofCourse(course: UUID): Future[RawJson] = {
    import JsonSql._
    import database.LwmPostgresProfile.api._

    db.run(sql"""
      select coalesce(json_agg(#$courseAuthorityJson), '[]') #$validAuthorities and a."COURSE" = $course
    """.as[RawJson].head)
  }

  /** Only course related roles can be assigned within a course. */
  def createInCourse(course: UUID, user: UUID, role: UUID): Future[RawJson] = {
    import JsonSql._

    val authority = AuthorityDb(user, role, Some(course))
    val action    = for {
      assignable <- roleDao.filterValidOnly(r => r.id === role && RoleDao.courseRelated(r)).exists.result
      _          <- if (assignable) DBIO.unit else DBIO.failed(new Throwable(s"role $role is not related to a course"))
      _          <- createQuery(authority)
      json       <- sql"""select #$courseAuthorityJson #$validAuthorities and a."ID" = ${authority.id}""".as[RawJson].head
    } yield json

    db.run(action.transactionally)
  }

  protected override def shouldUpdate(existing: AuthorityDb, toUpdate: AuthorityDb): Boolean = {
    existing.user == toUpdate.user && existing.course == toUpdate.course && existing.role == toUpdate.role
  }

  protected override def existsQuery(entity: AuthorityDb): Query[AuthorityTable, AuthorityDb, Seq] = {
    val approximately = List(userFilter(entity.user), roleFilter(entity.role))
    val sufficient    = entity.course.fold(approximately)(c => approximately.+:(courseFilter(c)))
    filterBy(sufficient)
  }

  protected override def toUniqueEntity(query: Query[AuthorityTable, AuthorityDb, Seq]): Future[Seq[Authority]] = {
    db.run(query.result.map(_.map(_.toUniqueEntity)))
  }
}

final class AuthorityDaoImpl @Inject() (val db: Database, val roleDao: RoleDao, val executionContext: ExecutionContext)
    extends AuthorityDao
