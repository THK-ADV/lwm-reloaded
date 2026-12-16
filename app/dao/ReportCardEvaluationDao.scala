package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql._
import dao.helper.TableFilter
import database._
import models._
import models.helper.EvaluationProperty
import service.ReportCardEvaluationService.FastForwardValue
import service.ReportCardEvaluationService.FireValue
import slick.jdbc.GetResult
import slick.jdbc.PostgresProfile.api._
import slick.lifted.TableQuery
import utils.date.DateTimeOps.SqlTimestampConverter

trait ReportCardEvaluationDao
    extends AbstractDao[ReportCardEvaluationTable, ReportCardEvaluationDb, ReportCardEvaluationLike] {

  import TableFilter.labelFilterEquals
  import TableFilter.labworkFilter
  import TableFilter.userFilter

  override val tableQuery = TableQuery[ReportCardEvaluationTable]

  /** The overall result of every evaluated student. `kind` tells whether all results were granted explicitly. */
  def results(course: UUID, labwork: UUID): Future[RawJson] = db.run(resultsQuery(course, labwork))

  /**
   * Evaluates all report cards of a labwork by its patterns and returns the overall results. Explicitly granted results
   * are kept, unchanged ones are not written.
   */
  def evaluate(course: UUID, labwork: UUID): Future[RawJson] = {
    val hasPatterns = sql"""
      select exists (
        select from "REPORT_CARD_EVALUATION_PATTERN" where "LABWORK" = $labwork and "INVALIDATED" is null
      )
    """.as[Boolean].head

    // A student has to meet all patterns which share an entry type, since a result is identified by its entry type.
    val merge = sqlu"""
      merge into "REPORT_CARD_EVALUATION" e
      using (
        select "STUDENT", "ENTRY_TYPE", bool_and(achieved >= "MIN") as passed, max(achieved) as achieved
        from (
          select r."STUDENT", p."ENTRY_TYPE", p."MIN", case p.property
            when ${EvaluationProperty.BoolBased.toString} then count(*) filter (where p."ENTRY_TYPE" = any(passed))
            else coalesce(sum(points) filter (where p."ENTRY_TYPE" = any(types)), 0)
          end as achieved
          from "REPORT_CARD_ENTRY" r
          #${ReportCardEntryDao.marks}
          cross join "REPORT_CARD_EVALUATION_PATTERN" p
          where r."LABWORK" = $labwork and r."INVALIDATED" is null
            and p."LABWORK" = $labwork and p."INVALIDATED" is null
          group by r."STUDENT", p."ID"
        ) counts
        group by "STUDENT", "ENTRY_TYPE"
      ) n
      on e."LABWORK" = $labwork and e."STUDENT" = n."STUDENT" and e."LABEL" = n."ENTRY_TYPE" and e."INVALIDATED" is null
      when matched and e."INT" not in ($FastForwardValue, $FireValue) and (e."BOOL", e."INT") <> (n.passed, n.achieved)
        then update set "BOOL" = n.passed, "INT" = n.achieved, "LAST_MODIFIED" = localtimestamp
      when not matched
        then insert ("ID", "STUDENT", "LABWORK", "LABEL", "BOOL", "INT", "LAST_MODIFIED")
        values (gen_random_uuid(), n."STUDENT", $labwork, n."ENTRY_TYPE", n.passed, n.achieved, localtimestamp)
    """

    transaction(for {
      _       <- ReportCardEntryDao.lockLabwork(course, labwork)
      defined <- hasPatterns
      _       <- if (defined) merge else DBIO.failed(new Throwable("no eval pattern defined"))
      results <- resultsQuery(course, labwork)
    } yield results)
  }

  private def resultsQuery(course: UUID, labwork: UUID) =
    sql"""
      select coalesce(json_agg(json_build_object(
        'student', #${person("u")},
        'passed', e.passed,
        'lastModified', #${lastModified("e")},
        'kind', e.kind
      ) order by u."LASTNAME", u."FIRSTNAME"), '[]')
      from (
        select e."STUDENT", bool_and(e."BOOL") as passed, max(e."LAST_MODIFIED") as "LAST_MODIFIED",
          case when bool_and(e."INT" = $FastForwardValue) then 'fastForward'
            when bool_and(e."INT" = $FireValue) then 'fire' end as kind
        from "REPORT_CARD_EVALUATION" e
        join "LABWORK" l on l."ID" = e."LABWORK"
        where e."LABWORK" = $labwork and l."COURSE" = $course and e."INVALIDATED" is null
        group by e."STUDENT"
      ) e
      join "USERS" u on u."ID" = e."STUDENT"
    """.as[RawJson].head

  /** The labwork next to every student who passed all evaluations, sorted by name. */
  def graduates(course: UUID, labwork: UUID): Future[Seq[(GraduatesLabwork, Graduate)]] = {
    implicit val getGraduate: GetResult[(GraduatesLabwork, Graduate)] = GetResult(r =>
      (GraduatesLabwork(r.<<, r.<<, r.<<), Graduate(r.<<, r.<<, r.<<, r.nextTimestamp().toLocalDateTime))
    )

    db.run(sql"""
      select c."LABEL", t."FIRSTNAME" || ' ' || t."LASTNAME", d."LABEL",
        u."LASTNAME", u."FIRSTNAME", coalesce(u."REGISTRATION_ID", ''), max(e."LAST_MODIFIED")
      from "REPORT_CARD_EVALUATION" e
      join "LABWORK" l on l."ID" = e."LABWORK"
      join "COURSES" c on c."ID" = l."COURSE"
      join "USERS" t on t."ID" = c."LECTURER"
      join "DEGREES" d on d."ID" = l."DEGREE"
      join "USERS" u on u."ID" = e."STUDENT"
      where l."ID" = $labwork and c."ID" = $course and e."INVALIDATED" is null
      group by c."ID", t."ID", d."ID", u."ID"
      having bool_and(e."BOOL")
      order by u."LASTNAME" collate "C", u."FIRSTNAME" collate "C"
    """.as[(GraduatesLabwork, Graduate)])
  }

  protected override def toAtomic(
      query: Query[ReportCardEvaluationTable, ReportCardEvaluationDb, Seq]
  ): Future[Seq[ReportCardEvaluationLike]] = {
    val mandatory = for {
      q        <- query
      labwork  <- q.labworkFk
      student  <- q.userFk
      course   <- labwork.courseFk
      degree   <- labwork.degreeFk
      semester <- labwork.semesterFk
      lecturer <- course.userFk
    } yield (q, labwork, student, course, degree, semester, lecturer)

    db.run(mandatory.result.map(_.map {
      case (e, l, u, c, d, s, lec) =>
        val labworkAtom = {
          val courseAtom = CourseAtom(c.label, c.description, c.abbreviation, lec.toUniqueEntity, c.semesterIndex, c.id)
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
        }

        ReportCardEvaluationAtom(u.toUniqueEntity, labworkAtom, e.label, e.bool, e.int, e.lastModified.dateTime, e.id)
    }))
  }

  protected override def toUniqueEntity(
      query: Query[ReportCardEvaluationTable, ReportCardEvaluationDb, Seq]
  ): Future[Seq[ReportCardEvaluationLike]] = {
    db.run(
      query.result.map(
        _.map(e => ReportCardEvaluation(e.student, e.labwork, e.label, e.bool, e.int, e.lastModified.dateTime, e.id))
      )
    )
  }

  protected override def existsQuery(
      entity: ReportCardEvaluationDb
  ): Query[ReportCardEvaluationTable, ReportCardEvaluationDb, Seq] = {
    filterBy(List(userFilter(entity.student), labworkFilter(entity.labwork), labelFilterEquals(entity.label)))
  }

  protected override def shouldUpdate(existing: ReportCardEvaluationDb, toUpdate: ReportCardEvaluationDb): Boolean = {
    existing.student == toUpdate.student &&
    existing.labwork == toUpdate.labwork &&
    existing.label == toUpdate.label
  }
}

final class ReportCardEvaluationDaoImpl @Inject() (val db: Database, val executionContext: ExecutionContext)
    extends ReportCardEvaluationDao
