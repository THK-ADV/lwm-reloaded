package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.TableFilter
import database.LabworkDb
import database.LabworkTable
import models._
import slick.jdbc.PostgresProfile.api._

object LabworkDao extends TableFilter[LabworkTable] {
  def publishedFilter(published: Boolean): TableFilterPredicate = _.published === published

  def subscribableFilter(subscribable: Boolean): TableFilterPredicate = _.subscribable === subscribable

  def courseFilter(course: UUID): TableFilterPredicate = _.course === course

  def semesterFilter(semester: UUID): TableFilterPredicate = _.semester === semester

  def degreeFilter(degree: UUID): TableFilterPredicate = _.degree === degree
}

trait LabworkDao extends AbstractDao[LabworkTable, LabworkDb, LabworkLike] {

  import LabworkDao.courseFilter
  import LabworkDao.degreeFilter
  import LabworkDao.semesterFilter
  import TableFilter.labelFilterEquals

  override val tableQuery: TableQuery[LabworkTable] = TableQuery[LabworkTable]

  protected override def shouldUpdate(existing: LabworkDb, toUpdate: LabworkDb): Boolean = {
    existing.semester == toUpdate.semester &&
    existing.course == toUpdate.course &&
    existing.degree == toUpdate.degree &&
    existing.label == toUpdate.label
  }

  protected override def existsQuery(entity: LabworkDb): Query[LabworkTable, LabworkDb, Seq] = {
    filterBy(
      List(
        semesterFilter(entity.semester),
        courseFilter(entity.course),
        degreeFilter(entity.degree),
        labelFilterEquals(entity.label)
      )
    )
  }

  protected override def toAtomic(query: Query[LabworkTable, LabworkDb, Seq]): Future[Seq[LabworkLike]] = {
    val joinedQuery = for {
      q <- query
      c <- q.courseFk
      s <- q.semesterFk
      d <- q.degreeFk
      l <- c.userFk
    } yield (q, c, s, d, l)

    db.run(joinedQuery.result.map(_.map {
      case (l, c, s, d, u) =>
        val courseAtom = CourseAtom(c.label, c.description, c.abbreviation, u.toUniqueEntity, c.semesterIndex, c.id)
        LabworkAtom(
          l.label,
          l.description,
          s.toUniqueEntity,
          courseAtom,
          d.toUniqueEntity,
          l.subscribable,
          l.published,
          l.id
        )
    }))
  }

  protected override def toUniqueEntity(query: Query[LabworkTable, LabworkDb, Seq]): Future[Seq[LabworkLike]] = {
    db.run(query.result.map(_.map(_.toUniqueEntity)))
  }
}

final class LabworkDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext) extends LabworkDao
