package dao

import java.sql.Connection

import scala.io.Source
import scala.util.Using

import base.PostgresDbSpec

final class EvaluationMigrationSpec extends PostgresDbSpec {
  import profile.api._

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] = DBIO.seq()

  private def execute(connection: Connection)(sql: String): Unit =
    Using.resource(connection.createStatement()) { statement => statement.execute(sql); () }

  private def rows(connection: Connection)(sql: String): List[String] =
    Using.resource(connection.createStatement()) { statement =>
      val result = statement.executeQuery(sql)
      Iterator.continually(result).takeWhile(_.next()).map(_.getString(1)).toList
    }

  private def up(version: Int) =
    Using.resource(Source.fromResource(s"evolutions/default/$version.sql"))(
      _.mkString.split("-- !Downs").head.replace(";;", ";")
    )

  "Evolution 7" should {
    "merge the results of a student without changing their outcome or date and turn patterns into rules" in {
      val upgrade = SimpleDBIO { ctx =>
        val run    = execute(ctx.connection)
        val select = rows(ctx.connection)

        // Isolated from the application's fresh database.
        run("create schema evaluations")
        run("set local search_path = evaluations")
        (1 to 6).foreach(i => run(up(i)))
        run("""
          insert into "USERS" ("ID", "CAMPUS_ID", "LASTNAME", "FIRSTNAME", "EMAIL", "STATUS", "LAST_MODIFIED")
            select md5(id)::uuid, id, '', '', '', 'student', now()
            from unnest(array['passed', 'failed', 'forward', 'fired', 'partly']) id;
          insert into "SEMESTERS" values ('', '', current_date, current_date, current_date, now(), md5('semester')::uuid);
          insert into "COURSES" values ('', '', '', md5('passed')::uuid, 1, now(), md5('course')::uuid);
          insert into "LABWORK" select label, '', md5('semester')::uuid, md5('course')::uuid, d."ID", false, false, now(),
              md5(label)::uuid
            from (select "ID" from "DEGREES" limit 1) d cross join unnest(array['rules', 'none']) label;
          insert into "REPORT_CARD_EVALUATION"
            select md5(student)::uuid, md5('rules')::uuid, label, bool, int, modified::timestamp, gen_random_uuid()
            from (values
              ('passed', 'Testat', true, 5, '2026-01-01 10:00'), ('passed', 'Bonus', true, 0, '2026-02-01 11:30:15.123'),
              ('failed', 'Testat', true, 5, '2026-01-01 10:00'), ('failed', 'Bonus', false, 0, '2026-01-01 10:00'),
              ('forward', 'Testat', true, 3201, '2026-01-02 10:00'), ('forward', 'Bonus', true, 3201, '2026-01-02 10:00'),
              ('fired', 'Testat', false, 3207, '2026-01-03 10:00'),
              ('partly', 'Testat', true, 3201, '2026-01-04 10:00'), ('partly', 'Bonus', true, 7, '2026-01-04 10:00')
            ) result(student, label, bool, int, modified);
          insert into "REPORT_CARD_EVALUATION" values
            (md5('passed')::uuid, md5('none')::uuid, 'Testat', false, 1, '2025-01-01', gen_random_uuid());
          insert into "REPORT_CARD_EVALUATION_PATTERN"
            select md5('rules')::uuid, type, min, property, now(), gen_random_uuid()
            from (values ('Testat', 5, 'bool'), ('Anwesenheitspflichtig', 0, 'bool'), ('Bonus', 80, 'int'))
              pattern(type, min, property);
        """)

        run(up(7))

        select("""
          select concat_ws(' ', u."CAMPUS_ID", l."LABEL", e."PASSED", e."EXPLICIT", e."LAST_MODIFIED")
          from "REPORT_CARD_EVALUATION" e join "USERS" u on u."ID" = e."STUDENT" join "LABWORK" l on l."ID" = e."LABWORK"
        """) should contain theSameElementsAs List(
          "passed rules t f 2026-02-01 11:30:15.123",
          "failed rules f f 2026-01-01 10:00:00",
          "forward rules t t 2026-01-02 10:00:00",
          "fired rules f t 2026-01-03 10:00:00",
          "partly rules t f 2026-01-04 10:00:00",
          "passed none f f 2025-01-01 00:00:00"
        )
        select("""select "LABEL" || ' ' || "EVALUATION_RULES" from "LABWORK"""") should contain theSameElementsAs List(
          """rules [{"min": 80, "entryType": "Bonus"}, {"min": 5, "entryType": "Testat"}]""",
          "none []"
        )
        run("""delete from "LABWORK" where "LABEL" = 'rules'""")
        select("""select count(*) from "REPORT_CARD_EVALUATION"""") shouldBe List("1")
      }
      runAsync(upgrade.transactionally)(_ => ())
    }
  }
}
