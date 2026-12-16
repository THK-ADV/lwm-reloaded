package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql
import dao.helper.TableFilter
import database.LabworkDb
import database.LabworkTable
import models._
import slick.jdbc.PostgresProfile.api._

object LabworkDao extends TableFilter[LabworkTable] {
  def courseFilter(course: UUID): TableFilterPredicate = _.course === course

  def semesterFilter(semester: UUID): TableFilterPredicate = _.semester === semester

  def degreeFilter(degree: UUID): TableFilterPredicate = _.degree === degree

  /** Key/value arguments of the labwork `l` as every page of lwm-ui uses it. */
  private val attributes =
    """'id', l."ID", 'label', l."LABEL", 'description', l."DESCRIPTION", 'subscribable', l."SUBSCRIBABLE",
      |'published', l."PUBLISHED",
      |'semester', json_build_object('id', s."ID", 'label', s."LABEL", 'abbreviation', s."ABBREVIATION",
      |  'start', s."START", 'end', s."END", 'examStart', s."EXAM_START"),
      |'course', json_build_object('id', c."ID", 'abbreviation', c."ABBREVIATION"),
      |'degree', json_build_object('id', d."ID", 'label', d."LABEL", 'abbreviation', d."ABBREVIATION")""".stripMargin

  private val validLabworks =
    """from "LABWORK" l
      |join "SEMESTERS" s on s."ID" = l."SEMESTER"
      |join "COURSES" c on c."ID" = l."COURSE"
      |join "DEGREES" d on d."ID" = l."DEGREE"
      |where l."INVALIDATED" is null""".stripMargin
}

trait LabworkDao extends AbstractDao[LabworkTable, LabworkDb, LabworkLike] {

  import LabworkDao.attributes
  import LabworkDao.courseFilter
  import LabworkDao.degreeFilter
  import LabworkDao.semesterFilter
  import LabworkDao.validLabworks
  import TableFilter.labelFilterEquals

  override val tableQuery: TableQuery[LabworkTable] = TableQuery[LabworkTable]

  def details(course: UUID, labwork: UUID): Future[Option[RawJson]] = {
    import JsonSql._

    db.run(sql"""
      select json_build_object(#$attributes) #$validLabworks and l."ID" = $labwork and l."COURSE" = $course
    """.as[RawJson].headOption)
  }

  /** `applications` is the number of valid applications, or `null` unless `withApplications`. */
  def ofCourse(course: UUID, semester: Option[UUID], withApplications: Boolean): Future[RawJson] = {
    import JsonSql._

    db.run(sql"""
      select coalesce(json_agg(json_build_object(#$attributes, 'applications', case when $withApplications then (
        select count(*) from "LABWORKAPPLICATIONS" a where a."LABWORK" = l."ID" and a."INVALIDATED" is null
      ) end)), '[]')
      #$validLabworks and l."COURSE" = $course and ($semester::uuid is null or l."SEMESTER" = $semester)
    """.as[RawJson].head)
  }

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
