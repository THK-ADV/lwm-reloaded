package database

import java.sql.Timestamp
import java.time.LocalDateTime
import java.util.UUID

import models.Authority
import models.UniqueDbEntity
import slick.jdbc.PostgresProfile.api._
import utils.date.DateTimeOps.LocalDateTimeConverter

class AuthorityTable(tag: Tag) extends Table[AuthorityDb](tag, "AUTHORITIES") with UniqueTable with UserIdTable {
  def role = column[UUID]("ROLE")

  def course = column[Option[UUID]]("COURSE")

  def courseFk = foreignKey("COURSES_fkey", course, TableQuery[CourseTable])(_.id.?)

  def roleFk = foreignKey("ROLES_fkey", role, TableQuery[RoleTable])(_.id)

  override def * = (user, role, course, lastModified, invalidated, id).mapTo[AuthorityDb]

  protected override def userColumnName: String = "USER"

  def hasRole(label: String) = roleFk.filter(_.label === label).exists
}

case class AuthorityDb(
    user: UUID,
    role: UUID,
    course: Option[UUID] = None,
    lastModified: Timestamp = LocalDateTime.now.timestamp,
    invalidated: Option[Timestamp] = None,
    id: UUID = UUID.randomUUID
) extends UniqueDbEntity {
  override def toUniqueEntity: Authority = Authority(user, role, course, id)
}
