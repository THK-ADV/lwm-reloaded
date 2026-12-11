package dao

import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import database.AnnotationDb
import database.AnnotationTable
import models.AnnotationLike
import models.AnnotationLike.Annotation
import models.AnnotationLike.AnnotationAtom
import slick.jdbc.JdbcProfile
import slick.jdbc.PostgresProfile.api.Database

trait AnnotationDao extends AbstractDao[AnnotationTable, AnnotationDb, AnnotationLike]

final class AnnotationDaoImpl @Inject() (
    val db: Database,
    val profile: JdbcProfile,
    implicit val executionContext: ExecutionContext,
) extends AnnotationDao {

  import dao.helper.TableFilter.reportCardEntryFilter
  import dao.helper.TableFilter.userFilter
  import profile.api._
  import utils.date.DateTimeOps.SqlTimestampConverter

  protected override def tableQuery = TableQuery[AnnotationTable]

  protected override def shouldUpdate(existing: AnnotationDb, toUpdate: AnnotationDb) =
    existing.reportCardEntry == toUpdate.reportCardEntry &&
      existing.author == toUpdate.author

  protected override def existsQuery(entity: AnnotationDb) =
    filterBy(List(userFilter(entity.author), reportCardEntryFilter(entity.reportCardEntry)))

  protected override def toAtomic(query: Query[AnnotationTable, AnnotationDb, Seq]): Future[Seq[AnnotationAtom]] = {
    val join = for {
      q <- query
      u <- q.userFk
    } yield (q, u)

    val action = join.result.map(_.map {
      case (annotation, author) =>
        AnnotationAtom(
          annotation.reportCardEntry,
          author.toUniqueEntity,
          annotation.message,
          annotation.lastModified.dateTime,
          annotation.id
        )
    })

    db.run(action)
  }

  protected override def toUniqueEntity(query: Query[AnnotationTable, AnnotationDb, Seq]): Future[Seq[Annotation]] =
    db.run(query.result.map(_.map(_.toUniqueEntity)))
}
