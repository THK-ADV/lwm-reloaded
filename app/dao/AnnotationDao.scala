package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql._
import database.AnnotationDb
import database.AnnotationTable
import models.AnnotationLike
import models.AnnotationLike.Annotation
import models.AnnotationLike.AnnotationAtom
import models.RawJson
import slick.jdbc.JdbcProfile
import slick.jdbc.PostgresProfile.api.Database

object AnnotationDao {

  /** Correlated subquery with the annotations of a report card entry, oldest first. */
  def annotations(reportCardEntry: String): String =
    s"""(select coalesce(json_agg(json_build_object(
       |    'id', a."ID",
       |    'author', ${person("au")},
       |    'message', a."MESSAGE",
       |    'lastModified', ${lastModified("a")}
       |  ) order by a."LAST_MODIFIED"), '[]')
       |  from "ANNOTATIONS" a join "USERS" au on au."ID" = a."AUTHOR"
       |  where a."REPORT_CARD_ENTRY" = $reportCardEntry."ID" and a."INVALIDATED" is null)""".stripMargin
}

trait AnnotationDao extends AbstractDao[AnnotationTable, AnnotationDb, AnnotationLike] {

  /** The annotations of a report card entry, if it belongs to the course. */
  def ofReportCardEntry(course: UUID, reportCardEntry: UUID): Future[Option[RawJson]]
}

final class AnnotationDaoImpl @Inject() (
    val db: Database,
    val profile: JdbcProfile,
    implicit val executionContext: ExecutionContext,
) extends AnnotationDao {

  import dao.helper.TableFilter.reportCardEntryFilter
  import dao.helper.TableFilter.userFilter
  import profile.api._
  import utils.date.DateTimeOps.SqlTimestampConverter

  override val tableQuery = TableQuery[AnnotationTable]

  def ofReportCardEntry(course: UUID, reportCardEntry: UUID): Future[Option[RawJson]] =
    db.run(sql"""
      select #${AnnotationDao.annotations("r")}
      from "REPORT_CARD_ENTRY" r join "LABWORK" l on l."ID" = r."LABWORK"
      where r."ID" = $reportCardEntry and l."COURSE" = $course
    """.as[RawJson].headOption)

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
