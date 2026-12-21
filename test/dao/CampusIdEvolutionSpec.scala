package dao

import scala.util.Using

import base.PostgresDbSpec

class CampusIdEvolutionSpec extends PostgresDbSpec {
  import profile.api._

  protected override def dependencies: DBIOAction[Unit, NoStream, Effect.Write] = DBIO.seq()

  private def insert(id: Option[String]) =
    sqlu"""
    insert into "USERS" ("ID", "CAMPUS_ID", "FIRSTNAME", "LASTNAME", "EMAIL", "STATUS", "LAST_MODIFIED")
    values (gen_random_uuid(), $id, 'First', 'Last', 'mail', 'employee', now())
  """

  private def applyMigration = {
    val script = db.run(sql"""select apply_script from play_evolutions where id = 5""".as[String].head).futureValue
    SimpleDBIO(ctx => Using.resource(ctx.connection.createStatement())(_.execute(script)))
  }

  "Evolution 5" should {
    "accept unlinked accounts and reject empty, padded, placeholder and case-duplicate CampusIDs" in {
      runAsyncSequence(insert(None), insert(None), insert(Some("Known")))
      for (id <- List("", " padded", "padded ", "???", "KNOWN"))
        async(db.run(insert(Some(id))).failed) { error =>
          error.asInstanceOf[java.sql.SQLException].getSQLState shouldBe (if (id == "KNOWN") "23505" else "23514")
        }
    }

    "stop an upgrade on unresolved duplicates without picking either account" in {
      val upgrade = DBIO.seq(
        sqlu"""drop index "USERS_CAMPUS_ID_unique"""",
        insert(Some("conflict")),
        insert(Some("Conflict")),
        applyMigration
      )
      async(db.run(upgrade.transactionally).failed)(_.asInstanceOf[java.sql.SQLException].getSQLState shouldBe "23505")
    }

    "convert legacy placeholders to unlinked accounts and remove the old index" in {
      val unlinked = sql"""select count(*) from "USERS" where "CAMPUS_ID" is null""".as[Long].head
      val before   = db.run(unlinked).futureValue
      runAsyncSequence(
        sqlu"""drop index "USERS_CAMPUS_ID_unique"""",
        sqlu"""alter table "USERS" drop constraint "USERS_CAMPUS_ID_valid"""",
        sqlu"""create index "USERS_CAMPUS_ID_idx" on "USERS" (lower("CAMPUS_ID"))""",
        insert(Some("???")),
        insert(Some("???")),
        applyMigration
      )
      runAsync(unlinked)(_ shouldBe (before + 2))
      runAsync(sql"""select to_regclass('"USERS_CAMPUS_ID_idx"') is null""".as[Boolean].head)(_ shouldBe true)
    }

    "apply to a consolidated schema without creating a second index" in {
      runAsyncSequence(applyMigration)
      runAsync(sql"""
        select indexname from pg_indexes where tablename = 'USERS' and indexdef like '%CAMPUS_ID%'
      """.as[String])(_ shouldBe Seq("USERS_CAMPUS_ID_unique"))
    }
  }
}
