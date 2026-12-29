package dao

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
import utils.Ops.ensure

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
  case object DisabledUser                             extends AccountDenied("user account is inactive")
  case object AmbiguousUser                            extends AccountDenied("ambiguous CampusID")

  case object MissingAccess extends AccountDenied("no active basic role")

  // Older installations can contain basic roles assigned through a course. Ignore them on every read.
  private val courseLabels = courseRelated.map(_.label).mkString("'", "', '", "'")
  private val validScope   =
    s"""((a."COURSE" is null and r."LABEL" in ('${Admin.label}', '${EmployeeRole.label}', '${StudentRole.label}'))
       |  or (a."COURSE" is not null and r."LABEL" in ($courseLabels)))""".stripMargin

  private[dao] val validGrants = s""""AUTHORITIES" a join "ROLES" r on r."ID" = a."ROLE" and $validScope"""

  // Legacy sync could change STATUS without replacing the old basic role.
  private val matchesStatus =
    s"""(r."LABEL" <> '${EmployeeRole.label}' or u."STATUS" in ${UserDao.staffStatuses})
       |and (r."LABEL" <> '${StudentRole.label}' or u."STATUS" = '${StudentStatus.label}')""".stripMargin

  private val validAuthorities =
    s"""from $validGrants
       |join "USERS" u on u."ID" = a."USER"
       |left join "COURSES" c on c."ID" = a."COURSE"
       |where u."DISABLED_AT" is null and $matchesStatus""".stripMargin
}

trait AuthorityDao extends AbstractDao[AuthorityTable, AuthorityDb, Authority] {

  import AuthorityDao._
  import dao.helper.TableFilter.userFilter

  override val tableQuery: TableQuery[AuthorityTable] = TableQuery[AuthorityTable]

  protected def roleDao: RoleDao

  def createBasicAuthorityFor(user: UserDb): DBIO[Unit] = {
    import JsonSql._
    val label = roleDao.roleOf(user.status).label
    sqlu"""
      insert into "AUTHORITIES" ("ID", "USER", "ROLE", "LAST_MODIFIED")
      select gen_random_uuid(), ${user.id}, "ID", now() from "ROLES" where "LABEL" = $label
    """.flatMap(created => ensure(created == 1, s"Missing or duplicate role $label"))
  }

  def deleteFromCourse(course: UUID, id: UUID): Future[AuthorityDb] = {
    val courseRoles = roleDao.rows.filter(RoleDao.courseRelated).map(_.id)
    db.run(deleteSingleQuery(rows.filter(a => a.id === id && a.course === course && a.role.in(courseRoles))))
  }

  /** Makes the lecturer a manager of the course unless they are one already. */
  def createCourseManager(course: UUID, lecturer: UUID): DBIO[Int] = {
    import JsonSql._
    val label = CourseManager.label
    sqlu"""
      insert into "AUTHORITIES" ("ID", "USER", "ROLE", "COURSE", "LAST_MODIFIED")
      select gen_random_uuid(), $lecturer, r."ID", $course, now() from "ROLES" r
      where r."LABEL" = $label and not exists (
        select from "AUTHORITIES" a
        where a."USER" = $lecturer and a."ROLE" = r."ID" and a."COURSE" = $course
      )
    """
  }

  /** Moves the course manager grant of a replaced lecturer to the new one, without duplicating an existing grant. */
  def transferCourseManagerQuery(course: UUID, from: UUID, to: UUID): DBIO[Int] = {
    import JsonSql._
    sqlu"""
      delete from "AUTHORITIES" a using "ROLES" r
      where a."ROLE" = r."ID" and r."LABEL" = ${CourseManager.label}
        and a."COURSE" = $course and a."USER" = $from
    """ >> createCourseManager(course, to)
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
        where a."USER" = ${user.id} and a."COURSE" is null
          and r."LABEL" in (${StudentRole.label}, ${EmployeeRole.label})
      ), retired as (
        delete from "AUTHORITIES" a using basic b where a."ID" = b."ID" and b.pos > 1
      )
      update "AUTHORITIES" a set "LAST_MODIFIED" = now(),
        "ROLE" = (select "ID" from "ROLES" where "LABEL" = $label)
      from basic b where a."ID" = b."ID" and b.pos = 1 and b."LABEL" <> $label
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

  /** None only if nobody has this CampusID, which makes lwm-ui register the user. Never picks one of several accounts. */
  def currentUser(campusId: String): Future[Option[CurrentUser]] = {
    import JsonSql._
    import database.LwmPostgresProfile.api._

    val query = sql"""
      select u."ID", u."DISABLED_AT" is null, u."STATUS" in #${UserDao.staffStatuses}, r."LABEL", a."COURSE"
      from "USERS" u left join (#$validGrants) on a."USER" = u."ID" and #$matchesStatus
      where lower(u."CAMPUS_ID") = lower($campusId)
    """.as[(UUID, Boolean, Boolean, Option[String], Option[UUID])]

    db.run(query).map { rows =>
      rows.headOption.map {
        case (id, _, _, _, _) if rows.exists(_._1 != id) => throw AmbiguousUser
        case (_, false, _, _, _)                         => throw DisabledUser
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
      assignable <- roleDao.rows.filter(r => r.id === role && RoleDao.courseRelated(r)).exists.result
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
}

final class AuthorityDaoImpl @Inject() (val db: Database, val roleDao: RoleDao, val executionContext: ExecutionContext)
    extends AuthorityDao
