package controllers.helper

trait TimeRangeFilter {
  lazy val dateAttribute  = "date"
  lazy val startAttribute = "start"
  lazy val endAttribute   = "end"
  lazy val sinceAttribute = "since"
  lazy val untilAttribute = "until"
}
