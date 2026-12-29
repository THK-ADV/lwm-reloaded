package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.NoEntityFound
import database.CourseDb
import database.CourseTable
import models.CourseAtom
import models.CourseLike
import slick.jdbc.PostgresProfile.api._

trait CourseDao extends AbstractDao[CourseTable, CourseDb, CourseLike] {

  import dao.helper.TableFilter.idFilter
  import dao.helper.TableFilter.userFilter

  override val tableQuery: TableQuery[CourseTable] = TableQuery[CourseTable]

  protected override def existsQuery(entity: CourseDb): Query[CourseTable, CourseDb, Seq] = {
    filterBy(List(userFilter(entity.lecturer), idFilter(entity.id)))
  }

  protected override def shouldUpdate(existing: CourseDb, toUpdate: CourseDb): Boolean =
    existing.lecturer == toUpdate.lecturer

  /** Replaces a course and returns its previous lecturer. */
  def replace(course: CourseDb): DBIO[UUID] = {
    val row = rows.filter(_.id === course.id)
    row.map(_.user).forUpdate.result.headOption.flatMap {
      case Some(previous) => row.update(course).map(_ => previous)
      case None           => DBIO.failed(NoEntityFound)
    }
  }

  protected override def toAtomic(query: Query[CourseTable, CourseDb, Seq]): Future[Seq[CourseLike]] = {
    val joinedQuery = for {
      q <- query
      l <- q.userFk
    } yield (q, l)

    db.run(joinedQuery.result.map(_.map {
      case (c, l) => CourseAtom(c.label, c.description, c.abbreviation, l.toUniqueEntity, c.semesterIndex, c.id)
    }))
  }
}

final class CourseDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext) extends CourseDao
