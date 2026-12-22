package dao

import java.sql.SQLException

import scala.io.Source
import scala.util.Using

import base.PostgresDbSpec

final class DeletionMigrationSpec extends PostgresDbSpec {
  import profile.api._

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] = DBIO.seq()

  // Exercise an upgrade with data, in a schema isolated from the application's fresh database.
  private def up(version: Int) =
    Using.resource(Source.fromResource(s"evolutions/default/$version.sql"))(
      _.mkString.split("-- !Downs").head.replace(";;", ";")
    )

  "Evolution 6" should {
    "roll back on a surviving reference and keep disabled logins and revoked grants closed on retry" in {
      val upgrade = SimpleDBIO { ctx =>
        val connection = ctx.connection
        Using.resource(connection.createStatement()) { statement =>
          def execute(sql: String): Unit = { statement.execute(sql); () }
          def count(sql: String): Int    =
            Using.resource(statement.executeQuery(sql)) { rows =>
              rows.next() shouldBe true
              rows.getInt(1)
            }
          execute("create schema legacy")
          execute("set local search_path = legacy")
          (1 to 5).foreach(i => execute(up(i)))
          execute("""
            insert into "USERS" ("ID","CAMPUS_ID","LASTNAME","FIRSTNAME","EMAIL","STATUS","LAST_MODIFIED","INVALIDATED")
            values (md5('staff')::uuid,'staff','','','','employee',now(),null),
                   (md5('blocked')::uuid,'blocked','','','','employee',now(),now());
            insert into "ROLES" values ('Administrator', now(), now(), md5('retired')::uuid),
              ('Mitarbeiter', now(), null, md5('current')::uuid);
            insert into "AUTHORITIES" values
              (md5('staff')::uuid, md5('retired')::uuid, null, now(), null, gen_random_uuid()),
              (md5('staff')::uuid, md5('current')::uuid, null, now(), now(), gen_random_uuid());
            insert into "SEMESTERS" values ('old','old',current_date,current_date,current_date,now(),now(),gen_random_uuid());
            insert into "COURSES" values ('','','',md5('staff')::uuid,1,now(),null,gen_random_uuid());
            insert into "LABWORK" select '','',s."ID", c."ID",d."ID",false,false,now(),null,gen_random_uuid()
              from "COURSES" c cross join "DEGREES" d cross join "SEMESTERS" s;
            insert into "TIMETABLE" select "ID",current_date,now(),null,gen_random_uuid() from "LABWORK";
            insert into "BLACKLIST" values
              ('retired',current_date,'08:00','09:00',true,now(),now(),gen_random_uuid()),
              ('current',current_date,'09:00','10:00',true,now(),null,gen_random_uuid());
            insert into "TIMETABLE_BLACKLIST" select t."ID",b."ID",gen_random_uuid()
              from "TIMETABLE" t cross join "BLACKLIST" b;
            insert into "REPORT_CARD_EVALUATION" select md5('blocked')::uuid,"ID",'Testat',true,1,now(),null,gen_random_uuid()
              from "LABWORK";
            insert into "LABWORKAPPLICATIONS" select "ID",md5('blocked')::uuid,now(),now(),gen_random_uuid() from "LABWORK";
            insert into "LABWORKAPPLICATION_FRIEND" select "ID",md5('staff')::uuid,now(),null,gen_random_uuid()
              from "LABWORKAPPLICATIONS";
          """)
          val savepoint = connection.setSavepoint()
          intercept[SQLException](execute(up(6))).getSQLState shouldBe "23503"
          connection.rollback(savepoint)
          count("""select count(*) from "AUTHORITIES" """) shouldBe 2
          count("""select count(*) from "LABWORKAPPLICATIONS" """) shouldBe 1
          execute("""update "SEMESTERS" set "INVALIDATED" = null""")
          execute(up(6))
          count(
            """select count(*) from "USERS" where "DISABLED_AT" is not null and "CAMPUS_ID" = 'blocked'"""
          ) shouldBe 1
          count("""select count(*) from "AUTHORITIES" """) shouldBe 0
          count("""select count(*) from "LABWORKAPPLICATION_FRIEND" """) shouldBe 0
          count("""select count(*) from "TIMETABLE" """) shouldBe 1
          count("""select count(*) from "BLACKLIST" """) shouldBe 1
          count("""select count(*) from "TIMETABLE_BLACKLIST" t join "BLACKLIST" b
            on b."ID" = t."BLACKLIST" where b."LABEL" = 'current'""") shouldBe 1
          count("""select count(*) from "REPORT_CARD_EVALUATION" """) shouldBe 1
          count(
            """select count(*) from information_schema.columns where table_schema='legacy' and column_name='INVALIDATED'"""
          ) shouldBe 0
          execute("""delete from "LABWORK" """)
          count("""select count(*) from "REPORT_CARD_EVALUATION" """) shouldBe 0
          count("""select count(*) from "USERS" """) shouldBe 2
        }
      }
      runAsync(upgrade.transactionally)(_ => ())
    }
  }
}
