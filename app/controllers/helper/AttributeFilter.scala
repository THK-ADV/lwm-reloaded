package controllers.helper

import play.api.mvc.AnyContent
import play.api.mvc.Request

trait AttributeFilter {

  protected lazy val atomicAttribute       = "atomic"
  protected lazy val validAttribute        = "valid"
  protected lazy val lastModifiedAttribute = "lastModified"

  protected case class DefaultAttributes(
      atomic: Boolean = true,
      valid: Boolean = true,
      lastModified: Option[String] = None
  )

  protected type QueryString = Map[String, Seq[String]]

  protected final def extractAttributes(
      queryString: QueryString,
      defaultAtomic: Boolean = true
  ): (QueryString, DefaultAttributes) = {
    val defaults = DefaultAttributes(
      atomic = atomicOf(queryString, defaultAtomic),
      valid = boolOf(queryString)(validAttribute).getOrElse(true),
      lastModified = valueOf(queryString)(lastModifiedAttribute).flatMap(_.toLongOption).map(_.toString)
    )
    (queryString - atomicAttribute - validAttribute - lastModifiedAttribute, defaults)
  }

  // Missing atomic uses the endpoint default. An explicit but invalid value means false.
  private def atomicOf(queryString: QueryString, default: Boolean): Boolean =
    queryString.get(atomicAttribute).fold(default)(_.headOption.flatMap(_.toBooleanOption).contains(true))

  protected final def intOf(queryString: QueryString)(attribute: String): Option[Int] =
    valueOf(queryString)(attribute).flatMap(_.toIntOption)

  protected final def boolOf(queryString: QueryString)(attribute: String): Option[Boolean] =
    valueOf(queryString)(attribute).flatMap(_.toBooleanOption)

  protected final def valueOf(queryString: QueryString)(attribute: String): Option[String] =
    queryString.get(attribute).flatMap(_.headOption)

  protected final def isAtomic(default: Boolean)(implicit request: Request[AnyContent]): Boolean =
    atomicOf(request.queryString, default)
}
