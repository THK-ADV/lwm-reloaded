package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.DatabaseExpander
import dao.helper.JsonSql
import dao.helper.TableFilter
import database._
import models._
import models.helper.GroupMember
import slick.dbio.Effect
import slick.jdbc
import slick.jdbc.PostgresProfile
import slick.jdbc.PostgresProfile.api._

trait GroupDao extends AbstractDao[GroupTable, GroupDb, Group] {

  import TableFilter.labelFilterEquals
  import TableFilter.labworkFilter

  override val tableQuery = TableQuery[GroupTable]

  val groupMembershipQuery: TableQuery[GroupMembershipTable] = TableQuery[GroupMembershipTable]

  /** The groups of a labwork with their members. */
  def ofLabwork(course: UUID, labwork: UUID): Future[RawJson] = {
    import database.LwmPostgresProfile.api._
    import JsonSql._

    db.run(sql"""
      select coalesce(json_agg(json_build_object(
        'id', g."ID",
        'label', g."LABEL",
        'members', (
          select coalesce(json_agg(#${person("u")}), '[]') from "GROUP_MEMBERSHIP" m
          join "USERS" u on u."ID" = m."STUDENT"
          where m."GROUP" = g."ID"
        )
      ) order by g."LABEL"), '[]')
      from "GROUP" g
      join "LABWORK" l on l."ID" = g."LABWORK"
      where g."LABWORK" = $labwork and l."COURSE" = $course and g."INVALIDATED" is null
    """.as[RawJson].head)
  }

  /** Rows of the group sheet. */
  def members(labwork: UUID): DBIO[Seq[GroupMember]] =
    (for {
      g <- filterBy(List(labworkFilter(labwork)))
      m <- groupMembershipQuery if m.group === g.id
      u <- m.userFk
    } yield (g.label, u))
      .sortBy { case (label, u) => (label, u.lastname, u.firstname) }
      .map { case (label, u) => (label, u.systemId, u.lastname, u.firstname, u.email) }
      .result
      .map(_.map(GroupMember.apply.tupled))

  protected override def toAtomic(query: Query[GroupTable, GroupDb, Seq]): Future[Seq[Group]] = toUniqueEntity(query)

  protected override def toUniqueEntity(query: Query[GroupTable, GroupDb, Seq]): Future[Seq[Group]] =
    db.run(
      query
        .joinLeft(groupMembershipQuery)
        .on(_.id === _.group)
        .map { case (g, m) => (g, m.map(_.user)) }
        .result
        .map(
          _.groupMap(_._1)(_._2)
            .map { case (g, members) => g.copy(members = members.flatten.toSet).toUniqueEntity }
            .toSeq
        )
    )

  protected override def existsQuery(entity: GroupDb): Query[GroupTable, GroupDb, Seq] =
    filterBy(List(labworkFilter(entity.labwork), labelFilterEquals(entity.label)))

  protected override def shouldUpdate(existing: GroupDb, toUpdate: GroupDb): Boolean =
    existing.labwork == toUpdate.labwork && existing.label == toUpdate.label

  protected override val databaseExpander: Option[DatabaseExpander[GroupDb]] = Some(new DatabaseExpander[GroupDb] {
    override def expandCreationOf[E <: Effect](
        entities: GroupDb*
    ): jdbc.PostgresProfile.api.DBIOAction[Seq[GroupDb], jdbc.PostgresProfile.api.NoStream, Effect.Write & Any] =
      for {
        _ <- groupMembershipQuery ++= entities.flatMap(g => g.members.map(s => GroupMembership(g.id, s)))
      } yield entities

    override def expandDeleteOf(entity: GroupDb): DBIOAction[GroupDb, NoStream, Effect.Write] =
      for {
        _ <- groupMembershipQuery.filter(_.group === entity.id).delete
      } yield entity

    override def expandUpdateOf(entity: GroupDb): DBIOAction[GroupDb, NoStream, Effect.Write & Effect.Write] =
      for {
        d <- expandDeleteOf(entity)
        c <- expandCreationOf(d)
      } yield c.head
  })

  protected override val schemas: List[PostgresProfile.DDL] = List(
    tableQuery.schema,
    groupMembershipQuery.schema
  )
}

final class GroupDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext) extends GroupDao
