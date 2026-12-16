package dao.helper

import java.util.UUID

import database.LwmPostgresProfile.api.simpleArrayColumnExtensionMethods
import database.LwmPostgresProfile.api.simpleUUIDListTypeMapper
import slick.jdbc.PostgresProfile.api._

object UuidColumn {

  extension (column: Rep[UUID]) {

    /** Like `inSet`, but sends one `uuid[]` parameter. The SQL text stays the same for any number of ids. */
    def isAnyOf(ids: Iterable[UUID]): Rep[Boolean] = column === ids.toList.bind.any
  }
}
