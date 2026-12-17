package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql
import dao.helper.TableFilter
import database._
import models._
import security.CurrentUser
import security.Grant
import security.LWMRole._
import slick.dbio.Effect
import slick.jdbc.PostgresProfile.api._

object AuthorityDao extends TableFilter[AuthorityTable] {

  def courseFilter(course: UUID): TableFilterPredicate = _.course.map(_ === course).getOrElse(false)

  def roleFilter(role: UUID): TableFilterPredicate = _.role === role

  /** What lwm-ui needs to know about an authority. Basic roles have no course. */
  private val authorityJson =
    s"""json_strip_nulls(json_build_object('id', a."ID", 'user', ${JsonSql.person("u")},
       |  'role', json_build_object('label', r."LABEL"),
       |  'course', case when c."ID" is not null then
       |    json_build_object('id', c."ID", 'abbreviation', c."ABBREVIATION") end))""".stripMargin

  case object InvalidatedUser extends Exception("user account is inactive")

  private[dao] val validGrants =
    """"AUTHORITIES" a join "ROLES" r on r."ID" = a."ROLE"
      |  and a."INVALIDATED" is null and r."INVALIDATED" is null""".stripMargin

  private val validAuthorities =
    s"""from $validGrants
       |join "USERS" u on u."ID" = a."USER"
       |left join "COURSES" c on c."ID" = a."COURSE"
       |where u."INVALIDATED" is null""".stripMargin
}

trait AuthorityDao extends AbstractDao[AuthorityTable, AuthorityDb, Authority] {

  import AuthorityDao._
  import dao.helper.TableFilter.userFilter

  override val tableQuery: TableQuery[AuthorityTable] = TableQuery[AuthorityTable]

  protected def roleDao: RoleDao

  def createBasicAuthorityFor(
      user: UserDb
  ): DBIOAction[AuthorityDb, NoStream, Effect.Read & Effect.Read & Effect.Write & Effect.Transactional] = {
    for {
      baseRole <- roleDao.byUserStatusQuery(user.status) if baseRole.isDefined
      baseAuth = AuthorityDb(user.id, baseRole.get.id)
      created <- createQuery(baseAuth)
    } yield created
  }

  def deleteFromCourse(course: UUID, id: UUID): Future[AuthorityDb] = {
    val query = for {
      q <- tableQuery if q.isValid && q.id === id && courseFilter(course)(q)
      r <- q.roleFk if !isBasicRole(r)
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

  private def isBasicRole(r: RoleTable) =
    r.label === StudentRole.label || r.label === EmployeeRole.label

  def createAssociatedAuthorities(course: CourseDb) = {
    (for {
      courseManager <- roleDao.byRoleLabelQuery(CourseManager.label) if courseManager.isDefined
      courseManagerAuth = AuthorityDb(course.lecturer, courseManager.head.id, Some(course.id))
      created <- createQuery(courseManagerAuth)
    } yield created).transactionally
  }

  /**
   * The user with the given system id and their valid roles. System ids are compared case-insensitively and are not
   * unique. Should several records match, user and roles come from one of them: active accounts first, then those with a
   * role, the exact match and the lowest id. Unknown users and accounts without a role return `None`. If all matches are
   * inactive it fails with `InvalidatedUser`, so that the client does not offer registration.
   */
  def currentUser(systemId: String): Future[Option[CurrentUser]] = {
    import JsonSql._
    import database.LwmPostgresProfile.api._

    val query = sql"""
      select u."ID", u."INVALIDATED" is null as active, r."LABEL", a."COURSE" from "USERS" u
      left join (#$validGrants) on a."USER" = u."ID"
      where lower(u."SYSTEM_ID") = lower($systemId)
      order by active desc, a."ID" is null, u."SYSTEM_ID" = $systemId desc, u."ID"
    """.as[(UUID, Boolean, Option[String], Option[UUID])]

    db.run(query).map { rows =>
      rows.headOption.flatMap {
        case (_, false, _, _)    => throw InvalidatedUser
        case (id, _, Some(_), _) =>
          Some(CurrentUser(id, rows.collect { case (`id`, _, Some(role), course) => Grant(role, course) }))
        case _ => None
      }
    }
  }

  def ofUser(user: UUID): Future[RawJson] = {
    import JsonSql._
    import database.LwmPostgresProfile.api._

    db.run(sql"""
      select coalesce(json_agg(#$authorityJson), '[]') #$validAuthorities and a."USER" = $user
    """.as[RawJson].head)
  }

  def ofCourse(course: UUID): Future[RawJson] = {
    import JsonSql._
    import database.LwmPostgresProfile.api._

    db.run(sql"""
      select coalesce(json_agg(#$authorityJson), '[]') #$validAuthorities and a."COURSE" = $course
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
      json       <- sql"""select #$authorityJson #$validAuthorities and a."ID" = ${authority.id}""".as[RawJson].head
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
