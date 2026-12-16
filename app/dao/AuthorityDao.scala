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
import slick.sql.FixedSqlAction

object AuthorityDao extends TableFilter[AuthorityTable] {

  def courseFilter(course: UUID): TableFilterPredicate = _.course.map(_ === course).getOrElse(false)

  def roleFilter(role: UUID): TableFilterPredicate = _.role === role

  /** What lwm-ui needs to know about an authority. Basic roles have no course. */
  private val authorityJson =
    s"""json_strip_nulls(json_build_object('id', a."ID", 'user', ${JsonSql.person("u")},
       |  'role', json_build_object('label', r."LABEL"),
       |  'course', case when c."ID" is not null then
       |    json_build_object('id', c."ID", 'abbreviation', c."ABBREVIATION") end))""".stripMargin

  private val validAuthorities =
    """from "AUTHORITIES" a
      |join "USERS" u on u."ID" = a."USER"
      |join "ROLES" r on r."ID" = a."ROLE"
      |left join "COURSES" c on c."ID" = a."COURSE"
      |where a."INVALIDATED" is null""".stripMargin
}

trait AuthorityDao extends AbstractDao[AuthorityTable, AuthorityDb, AuthorityLike] {

  import AuthorityDao._
  import dao.helper.TableFilter.userFilter

  override val tableQuery: TableQuery[AuthorityTable] = TableQuery[AuthorityTable]

  protected def roleDao: RoleDao

  def isAdmin(user: UUID): Future[Boolean] =
    db.run(filterValidOnly(a => a.user === user && a.hasRole(Admin.label)).exists.result)

  def deleteCourseManagerQuery(course: CourseDb): FixedSqlAction[Int, NoStream, Effect.Write] = {
    filterValidOnly { a =>
      a.user === course.lecturer &&
      a.course.map(_ === course.id).getOrElse(false) &&
      a.roleFk.filter(_.label === CourseManager.label).exists
    }.delete
  }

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

  def deleteAssociatedAuthorities(course: CourseDb) = {
    deleteCourseManagerQuery(course)
  }

  def updateAssociatedAuthorities(oldCourse: CourseDb, newCourse: CourseDb) = {
    deleteAssociatedAuthorities(oldCourse).zip(createAssociatedAuthorities(newCourse)).transactionally
  }

  /**
   * The user with the given system id and their valid roles, or `None` without any. System ids are compared
   * case-insensitively. Should two users share one, all roles count and the exact match is preferred as the identity.
   */
  def currentUser(systemId: String): Future[Option[CurrentUser]] = {
    import JsonSql._
    import database.LwmPostgresProfile.api._

    val query = sql"""
      select u."ID", r."LABEL", a."COURSE" from "USERS" u
      join "AUTHORITIES" a on a."USER" = u."ID" and a."INVALIDATED" is null
      join "ROLES" r on r."ID" = a."ROLE" and r."INVALIDATED" is null
      where lower(u."SYSTEM_ID") = lower($systemId)
      order by u."SYSTEM_ID" = $systemId desc, u."ID"
    """.as[(UUID, String, Option[UUID])]

    // System ids are not unique. Take user and roles from one record, the same as UserDao.getBySystemId.
    db.run(query).map { rows =>
      rows.headOption.map {
        case (id, _, _) =>
          CurrentUser(id, rows.collect { case (`id`, role, course) => Grant(role, course) })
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

  protected override def toAtomic(query: Query[AuthorityTable, AuthorityDb, Seq]): Future[Seq[AuthorityLike]] = {
    val joinedQuery = for { // TODO wait for https://github.com/slick/slick/issues/179
      ((a, c), l) <- query
        .joinLeft(TableQuery[CourseTable])
        .on(_.course === _.id)
        .joinLeft(TableQuery[UserTable])
        .on(_._2.map(_.user) === _.id)
      u <- a.userFk
      r <- a.roleFk
    } yield (a, u, r, c, l)

    val action = joinedQuery.result.map(
      _.groupBy(_._1.id)
        .map {
          case (id, dependencies) =>
            val (_, user, role, maybeCourse, maybeLecturer) = dependencies.head
            val maybeCourseAtom                             = maybeCourse.zip(maybeLecturer).map {
              case (c, l) => CourseAtom(c.label, c.description, c.abbreviation, l.toUniqueEntity, c.semesterIndex, c.id)
            }
            AuthorityAtom(user.toUniqueEntity, role.toUniqueEntity, maybeCourseAtom, id)
        }
        .toSeq
    )

    db.run(action)
  }

  protected override def toUniqueEntity(query: Query[AuthorityTable, AuthorityDb, Seq]): Future[Seq[AuthorityLike]] = {
    db.run(query.result.map(_.map(_.toUniqueEntity)))
  }
}

final class AuthorityDaoImpl @Inject() (val db: Database, val roleDao: RoleDao, val executionContext: ExecutionContext)
    extends AuthorityDao
