package dao

import java.util.UUID
import javax.inject.Inject

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

import dao.helper.JsonSql._
import dao.helper.NoEntityFound
import database.LwmPostgresProfile.api._
import database.ReportCardEvaluationTable
import models.EvaluationRule
import models.Graduate
import models.GraduatesLabwork
import models.RawJson
import models.ReportCardEntryType.Attendance
import models.ReportCardEntryType.Bonus
import play.api.libs.json.Json
import slick.jdbc.GetResult
import utils.Ops.ensure

trait ReportCardEvaluationDao {

  /** The rules of all labworks in a semester next to the appointments and entry types they can refer to. */
  def rules(course: UUID, semester: UUID): Future[RawJson]

  /** Replaces the rules of all given labworks. Existing results do not change before the next evaluation. */
  def updateRules(course: UUID, labworks: Set[UUID], rules: List[EvaluationRule]): Future[Int]

  /**
   * How many students of each labwork meet the rules, one by one and in total, and what an evaluation by them would
   * change.
   */
  def preview(course: UUID, labworks: Set[UUID], rules: List[EvaluationRule], evaluator: UUID): Future[RawJson]

  /** Everyone with a report card or a result. `passed` is null as long as there is no result. */
  def results(course: UUID, labwork: UUID): Future[RawJson]

  /**
   * Evaluates the report cards of all given labworks by their rules and returns how many results are passed and failed
   * afterwards. The `rules` are those the evaluator agreed to, so nothing happens if any of the labworks has other ones
   * by now. Those who already passed are skipped unless `overwrite` is set. Explicit decisions always stay and unchanged
   * results are not written. An `evaluator` who takes part in a labwork is left to someone else.
   */
  def evaluate(
      course: UUID,
      labworks: Set[UUID],
      rules: List[EvaluationRule],
      overwrite: Boolean,
      evaluator: UUID
  ): Future[RawJson]

  /** Decides on a participant explicitly and returns the results. */
  def decide(course: UUID, labwork: UUID, student: UUID, passed: Boolean): Future[RawJson]

  /** Takes an explicit decision back, so that the next evaluation applies again. Returns the results. */
  def withdraw(course: UUID, labwork: UUID, student: UUID): Future[RawJson]

  /** The labwork next to every student who passed it, sorted by name. */
  def graduates(course: UUID, labwork: UUID): Future[Seq[(GraduatesLabwork, Graduate)]]
}

object ReportCardEvaluationDao {

  /**
   * Sets a result which no evaluation changes. Its date tells the examination office when the student passed, so
   * confirming a result keeps it.
   */
  def decision(labwork: UUID, student: UUID, passed: Boolean): DBIO[Int] =
    sqlu"""
      insert into "REPORT_CARD_EVALUATION" as e ("STUDENT", "LABWORK", "PASSED", "EXPLICIT", "LAST_MODIFIED")
      values ($student, $labwork, $passed, true, localtimestamp)
      on conflict ("STUDENT", "LABWORK") do update set "PASSED" = excluded."PASSED", "EXPLICIT" = true,
        "LAST_MODIFIED" = case when e."PASSED" = excluded."PASSED" then e."LAST_MODIFIED" else localtimestamp end
    """
}

final class ReportCardEvaluationDaoImpl @Inject() (db: Database, private implicit val ctx: ExecutionContext)
    extends ReportCardEvaluationDao {

  import ReportCardEvaluationDao._

  /**
   * Which rules each student except for the evaluator meets as `achieved` and whether these are all of them as
   * `outcome`. Needs a row `given` with the labwork, the evaluator and the rules. Joining it laterally keeps the planner
   * on the indices, while a join with all labworks at once reads whole tables. The types of a card are read once,
   * regardless of the number of rules.
   */
  private val outcome =
    s"""rule as (
       |  select * from rows from (
       |    jsonb_to_recordset(given.rules)
       |      as ("entryType" text, "min" int, "entries" int[], "attendanceEntries" int[])
       |  ) with ordinality as r(type, min, entries, attendances, position)
       |), achieved as (
       |  select r."STUDENT", rule.position, rule.min <= coalesce(
       |    sum(case when rule.type = '${Bonus.entryType}' then t."INT" when t."BOOL" then 1 end) filter (where
       |      t."ENTRY_TYPE" = rule.type and (rule.entries is null or r."ASSIGNMENT_INDEX" = any(rule.entries))
       |      or t."ENTRY_TYPE" = '${Attendance.entryType}' and r."ASSIGNMENT_INDEX" = any(rule.attendances)
       |    ), 0) as met
       |  from "REPORT_CARD_ENTRY" r
       |  left join "REPORT_CARD_ENTRY_TYPE" t on t."REPORT_CARD_ENTRY" = r."ID"
       |  cross join rule
       |  where r."LABWORK" = given.labwork and r."STUDENT" <> given.evaluator
       |  group by r."STUDENT", rule.position, rule.min
       |), outcome as (
       |  select "STUDENT", bool_and(met) as passed from achieved group by "STUDENT"
       |)""".stripMargin

  override def rules(course: UUID, semester: UUID): Future[RawJson] =
    db.run(sql"""
      select coalesce(json_agg(json_build_object(
        'id', l."ID",
        'label', l."LABEL",
        'rules', l."EVALUATION_RULES",
        'entries', (
          select coalesce(json_agg(json_build_object('index', e.index, 'label', e.label, 'types', e.types)
            order by e.index), '[]')
          from (
            select r."ASSIGNMENT_INDEX" as index, min(r."LABEL") as label, json_agg(distinct t."ENTRY_TYPE") as types
            from "REPORT_CARD_ENTRY" r join "REPORT_CARD_ENTRY_TYPE" t on t."REPORT_CARD_ENTRY" = r."ID"
            where r."LABWORK" = l."ID"
            group by r."ASSIGNMENT_INDEX"
          ) e
        )
      ) order by l."LABEL"), '[]')
      from "LABWORK" l
      where l."COURSE" = $course and l."SEMESTER" = $semester
    """.as[RawJson].head)

  override def updateRules(course: UUID, labworks: Set[UUID], rules: List[EvaluationRule]): Future[Int] =
    db.run((for {
      _       <- LabworkScope.lock(course, labworks)
      _       <- ensureSelectable(labworks, rules)
      updated <- sqlu"""
        update "LABWORK" set "EVALUATION_RULES" = ${json(rules)}::jsonb where "ID" = any(${labworks.toSeq})
      """
    } yield updated).transactionally)

  override def preview(
      course: UUID,
      labworks: Set[UUID],
      rules: List[EvaluationRule],
      evaluator: UUID
  ): Future[RawJson] =
    db.run(for {
      _        <- LabworkScope.check(course, labworks)
      _        <- ensureEvaluable(labworks, rules)
      previews <- sql"""
        select json_agg(preview) from (
          select unnest(${labworks.toSeq}) as labwork, $evaluator::uuid as evaluator, ${json(rules)}::jsonb as rules
        ) given cross join lateral (
          with #$outcome
          select json_build_object(
            'labwork', labwork,
            'students', count(*),
            'passed', count(*) filter (where o.passed),
            'met', (
              select json_agg(students order by position) from (
                select position, count(*) filter (where met) as students
                from rule left join achieved using (position) group by position
              ) met
            ),
            'added', json_build_object(
              'passed', count(*) filter (where e."STUDENT" is null and o.passed),
              'failed', count(*) filter (where e."STUDENT" is null and not o.passed)
            ),
            'improved', coalesce(json_agg(#${person("u")} order by u."LASTNAME", u."FIRSTNAME")
              filter (where not e."EXPLICIT" and not e."PASSED" and o.passed), '[]'),
            'revoked', coalesce(json_agg(#${person("u")} order by u."LASTNAME", u."FIRSTNAME")
              filter (where not e."EXPLICIT" and e."PASSED" and not o.passed), '[]'),
            'explicit', count(*) filter (where e."EXPLICIT"),
            'alreadyPassed', (
              select count(*) from "REPORT_CARD_EVALUATION" where "LABWORK" = labwork and "PASSED"
            )
          ) as preview
          from outcome o
          join "USERS" u on u."ID" = o."STUDENT"
          left join "REPORT_CARD_EVALUATION" e on e."LABWORK" = labwork and e."STUDENT" = o."STUDENT"
        ) labwork_preview
      """.as[RawJson].head
    } yield previews)

  override def results(course: UUID, labwork: UUID): Future[RawJson] = db.run(resultsQuery(course, labwork))

  override def evaluate(
      course: UUID,
      labworks: Set[UUID],
      rules: List[EvaluationRule],
      overwrite: Boolean,
      evaluator: UUID
  ): Future[RawJson] =
    db.run((for {
      _       <- LabworkScope.lock(course, labworks)
      current <- sql"""
        select bool_and("EVALUATION_RULES" = ${json(rules)}::jsonb) from "LABWORK" where "ID" = any(${labworks.toSeq})
      """.as[Boolean].head
      _ <- ensure(current, "Die Bestehensregeln wurden inzwischen geändert. Bitte die Seite neu laden.")
      _ <- ensureEvaluable(labworks, rules)
      _ <- sqlu"""
        insert into "REPORT_CARD_EVALUATION" as e ("STUDENT", "LABWORK", "PASSED", "EXPLICIT", "LAST_MODIFIED")
        select "STUDENT", labwork, passed, false, localtimestamp from (
          select unnest(${labworks.toSeq}) as labwork, $evaluator::uuid as evaluator, ${json(rules)}::jsonb as rules
        ) given cross join lateral (
          with #$outcome select * from outcome
        ) labwork_outcome
        on conflict ("STUDENT", "LABWORK") do update
        set "PASSED" = excluded."PASSED", "LAST_MODIFIED" = excluded."LAST_MODIFIED"
        where not e."EXPLICIT" and e."PASSED" <> excluded."PASSED" and ($overwrite or not e."PASSED")
      """
      results <- sql"""
        select json_build_object(
          'passed', count(*) filter (where "PASSED"),
          'failed', count(*) filter (where not "PASSED")
        ) from "REPORT_CARD_EVALUATION" where "LABWORK" = any(${labworks.toSeq})
      """.as[RawJson].head
    } yield results).transactionally)

  override def decide(course: UUID, labwork: UUID, student: UUID, passed: Boolean): Future[RawJson] =
    change(course, labwork)(for {
      participates <- sql"""
        select exists (select from "REPORT_CARD_ENTRY" where "LABWORK" = $labwork and "STUDENT" = $student)
          or exists (select from "REPORT_CARD_EVALUATION" where "LABWORK" = $labwork and "STUDENT" = $student)
      """.as[Boolean].head
      _ <- if (participates) decision(labwork, student, passed) else DBIO.failed(NoEntityFound)
    } yield ())

  override def withdraw(course: UUID, labwork: UUID, student: UUID): Future[RawJson] =
    change(course, labwork)(
      TableQuery[ReportCardEvaluationTable]
        .filter(e => e.labwork === labwork && e.user === student && e.explicit)
        .delete
        .flatMap(withdrawn => if (withdrawn > 0) DBIO.successful(()) else DBIO.failed(NoEntityFound))
    )

  override def graduates(course: UUID, labwork: UUID): Future[Seq[(GraduatesLabwork, Graduate)]] = {
    implicit val getGraduate: GetResult[(GraduatesLabwork, Graduate)] = GetResult(
      using r => (GraduatesLabwork(r.<<, r.<<, r.<<), Graduate(r.<<, r.<<, r.<<, r.nextTimestamp().toLocalDateTime))
    )

    db.run(sql"""
      select c."LABEL", t."FIRSTNAME" || ' ' || t."LASTNAME", d."LABEL",
        u."LASTNAME", u."FIRSTNAME", coalesce(u."REGISTRATION_ID", ''), e."LAST_MODIFIED"
      from "REPORT_CARD_EVALUATION" e
      join "LABWORK" l on l."ID" = e."LABWORK"
      join "COURSES" c on c."ID" = l."COURSE"
      join "USERS" t on t."ID" = c."LECTURER"
      join "DEGREES" d on d."ID" = l."DEGREE"
      join "USERS" u on u."ID" = e."STUDENT"
      where l."ID" = $labwork and c."ID" = $course and e."PASSED"
      order by u."LASTNAME" collate "C", u."FIRSTNAME" collate "C"
    """.as[(GraduatesLabwork, Graduate)])
  }

  private def json(rules: List[EvaluationRule]): String = Json.stringify(Json.toJson(rules))

  private def resultsQuery(course: UUID, labwork: UUID) =
    sql"""
      select coalesce(json_agg(json_build_object(
        'student', #${person("u")},
        'passed', e."PASSED",
        'explicit', coalesce(e."EXPLICIT", false),
        'lastModified', #${lastModified("e")}
      ) order by u."LASTNAME", u."FIRSTNAME"), '[]')
      from (
        select "STUDENT" from "REPORT_CARD_ENTRY" where "LABWORK" = $labwork
        union
        select "STUDENT" from "REPORT_CARD_EVALUATION" where "LABWORK" = $labwork
      ) participant
      join "USERS" u on u."ID" = participant."STUDENT"
      left join "REPORT_CARD_EVALUATION" e on e."LABWORK" = $labwork and e."STUDENT" = u."ID"
      where exists (select from "LABWORK" where "ID" = $labwork and "COURSE" = $course)
    """.as[RawJson].head

  /** Changes results while nobody else does and returns all of them. */
  private def change(course: UUID, labwork: UUID)(action: DBIO[Unit]): Future[RawJson] =
    db.run((LabworkScope.lock(course, labwork) >> action >> resultsQuery(course, labwork)).transactionally)

  private def ensureEvaluable(labworks: Set[UUID], rules: List[EvaluationRule]): DBIO[Unit] =
    ensure(rules.nonEmpty, "Für dieses Praktikum sind keine Bestehensregeln festgelegt.") >>
      ensureSelectable(labworks, rules)

  /**
   * Selected appointments which no report card of a labwork has would fail everyone there without telling why. An
   * attendance next to a certificate would count the appointment twice. `materialized` and `offset 0` keep the planner
   * from reading the entry types of all labworks.
   */
  private def ensureSelectable(labworks: Set[UUID], rules: List[EvaluationRule]): DBIO[Unit] =
    sql"""
      with card as materialized (
        select "ID", "LABWORK", "ASSIGNMENT_INDEX" from "REPORT_CARD_ENTRY" where "LABWORK" = any(${labworks.toSeq})
      )
      select distinct rule."entryType", l."LABEL"
      from jsonb_to_recordset(${json(rules)}::jsonb)
        as rule("entryType" text, "entries" int[], "attendanceEntries" int[])
      cross join lateral (
        select unnest(rule."entries"), rule."entryType", true
        union all
        select unnest(rule."attendanceEntries"), ${Attendance.entryType}, true
        union all
        select unnest(rule."attendanceEntries"), rule."entryType", false
      ) as needed(index, type, present)
      join "LABWORK" l on l."ID" = any(${labworks.toSeq})
      where needed.present <> exists (
        select from card join "REPORT_CARD_ENTRY_TYPE" t on t."REPORT_CARD_ENTRY" = card."ID"
        where card."LABWORK" = l."ID" and card."ASSIGNMENT_INDEX" = needed.index and t."ENTRY_TYPE" = needed.type
        offset 0
      )
    """
      .as[(String, String)]
      .flatMap { unsuitable =>
        def all(names: Seq[String]) = names.distinct.sorted.mkString(", ")
        ensure(
          unsuitable.isEmpty,
          s"Die Regel für ${all(unsuitable.map(_._1))} passt nicht zu den Terminen in den Notenheften von " +
            s"${all(unsuitable.map(_._2))}."
        )
      }
}
