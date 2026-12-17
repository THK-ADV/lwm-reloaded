package database

import com.github.tminglei.slickpg.ExPostgresProfile
import com.github.tminglei.slickpg.PgArraySupport

/**
 * Adds slick-pg's array support, e.g. `Seq[UUID]` as a single `uuid[]` parameter of plain SQL.
 * Actions built with this profile run on the regular [[slick.jdbc.PostgresProfile]] database.
 */
trait LwmPostgresProfile extends ExPostgresProfile with PgArraySupport {
  override val api: ExtPostgresAPI & SimpleArrayImplicits & SimpleArrayPlainImplicits =
    new ExtPostgresAPI with SimpleArrayImplicits with SimpleArrayPlainImplicits {}
}

object LwmPostgresProfile extends LwmPostgresProfile
