package dao.helper

import scala.concurrent.ExecutionContext

import slick.jdbc.PostgresProfile.api._

trait Core {
  def db: Database

  protected implicit def executionContext: ExecutionContext
}
