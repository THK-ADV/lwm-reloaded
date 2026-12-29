package dao

import base.PostgresDbSpec

class CampusIdEvolutionSpec extends PostgresDbSpec {
  import profile.api._

  private def insert(id: Option[String]) =
    sqlu"""
    insert into "USERS" ("ID", "CAMPUS_ID", "FIRSTNAME", "LASTNAME", "EMAIL", "STATUS", "LAST_MODIFIED")
    values (gen_random_uuid(), $id, 'First', 'Last', 'mail', 'employee', now())
  """

  "Evolution 5" should {
    "accept unlinked accounts and reject empty, padded, placeholder and case-duplicate CampusIDs" in {
      runAsyncSequence(insert(None), insert(None), insert(Some("Known")))
      for (id <- List("", " padded", "padded ", "???", "KNOWN"))
        async(db.run(insert(Some(id))).failed) { error =>
          error.asInstanceOf[java.sql.SQLException].getSQLState shouldBe (if (id == "KNOWN") "23505" else "23514")
        }
    }
  }
}
