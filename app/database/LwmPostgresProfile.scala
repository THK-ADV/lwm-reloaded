package database

import com.github.tminglei.slickpg.ExPostgresProfile
import com.github.tminglei.slickpg.PgArraySupport
import slick.basic.Capability
import slick.jdbc.JdbcCapabilities

/**
 * Adds slick-pg's array support, e.g. `Seq[UUID]` as a single `uuid[]` parameter of plain SQL, and native bulk upserts.
 * Actions built with this profile run on the regular [[slick.jdbc.PostgresProfile]] database.
 */
trait LwmPostgresProfile extends ExPostgresProfile with PgArraySupport {
  override val api: ExtPostgresAPI & SimpleArrayImplicits & SimpleArrayPlainImplicits =
    new ExtPostgresAPI with SimpleArrayImplicits with SimpleArrayPlainImplicits {}

  protected override def computeCapabilities: Set[Capability] =
    super.computeCapabilities + JdbcCapabilities.insertOrUpdate
}

object LwmPostgresProfile extends LwmPostgresProfile
