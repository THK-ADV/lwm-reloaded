package keycloakapi

import java.util.Locale
import java.util.UUID

import database.helper.UserStatus
import database.helper.UserStatus._
import database.UserDb
import play.api.libs.json._

/** The same CampusID profile is returned in access tokens and by the realm's user API. */
case class KeycloakUser(
    firstname: String,
    lastname: String,
    email: String,
    campusId: String,
    status: UserStatus,
    studyPrograms: List[String],
    registrationId: Option[String]
) {
  def toUserDb(degrees: Map[String, UUID]): UserDb = {
    val enrollment = Option.when(status == StudentStatus) {
      require(registrationId.exists(_.nonEmpty), "missing student number")
      val candidates =
        studyPrograms.iterator.flatMap(code =>
          KeycloakUser.lwmDegreesByProgram.getOrElse(code.toLowerCase(Locale.ROOT), Nil)
        )
      (candidates ++ Iterator("sonstiges"))
        .flatMap(degrees.get)
        .nextOption()
        .getOrElse(throw new IllegalStateException("Missing degree Sonstiges"))
    }
    UserDb(
      campusId,
      lastname,
      firstname,
      email,
      status,
      registrationId.filter(_ => status == StudentStatus),
      enrollment
    )
  }
}

object KeycloakUser {
  // Tried in order: the exact code, then the older LWM abbreviations. Any other code falls back to Sonstiges.
  private val lwmDegreesByProgram = Map(
    "ifb" -> List("ifb", "inf", "ai"),
    "inf" -> List("inf", "ai"),
    "ai"  -> List("ai"),
    "mib" -> List("mib", "mi"),
    "mi"  -> List("mi"),
    "itm" -> List("itm"),
    "wii" -> List("wii", "wi"),
    "wi"  -> List("wi"),
    "mim" -> List("mim", "mi"),
    "dss" -> List("dss", "ds")
  )

  private def status(affiliations: List[String]): JsResult[UserStatus] = {
    val types = affiliations.map(_.toLowerCase(Locale.ROOT)).toSet
    if (types("professor")) JsSuccess(LecturerStatus)
    else if (types("employee") || types("staff")) JsSuccess(EmployeeStatus)
    else if (types("student")) JsSuccess(StudentStatus)
    else JsError("unsupported CampusID affiliation")
  }

  private def text(value: JsLookupResult): JsResult[String] =
    value.validate[String].map(_.trim).filter(JsError("empty attribute"))(_.nonEmpty)

  private def values(attributes: JsValue, key: String): JsResult[List[String]] =
    (attributes \ key).toOption match {
      case None | Some(JsNull) => JsSuccess(Nil)
      case Some(JsString(s))   => JsSuccess(List(s.trim).filter(_.nonEmpty))
      case Some(xs)            => xs.validate[List[String]].map(_.map(_.trim).filter(_.nonEmpty).distinct)
    }

  private def read(
      json: JsValue,
      attributes: JsValue,
      first: String,
      last: String,
      username: String
  ): JsResult[KeycloakUser] =
    for {
      firstname    <- text(json \ first)
      lastname     <- text(json \ last)
      email        <- text(json \ "email")
      campusId     <- text(json \ username).filter(JsError("missing CampusID"))(_ != UserDb.MissingCampusId)
      affiliations <- values(attributes, "campus-affiliation-type")
      role         <- status(affiliations)
      programs     <- values(attributes, "campus-study-program")
      ids          <- values(attributes, "student-id")
      registration <-
        if (role != StudentStatus) JsSuccess(None)
        else
          ids match {
            case id :: Nil => JsSuccess(Some(id))
            case _         => JsError("expected one student number")
          }
    } yield KeycloakUser(firstname, lastname, email, campusId.toLowerCase(Locale.ROOT), role, programs, registration)

  def fromClaims(json: JsValue): JsResult[KeycloakUser] =
    read(json, json, "given_name", "family_name", "preferred_username")

  def orFail[A](result: JsResult[A]): A =
    result.fold(e => throw new IllegalArgumentException(e.flatMap(_._2).map(_.message).mkString(", ")), identity)

  implicit val reads: Reads[KeycloakUser] = Reads { json =>
    if (!(json \ "enabled").asOpt[Boolean].contains(true) || (json \ "federationLink").asOpt[String].isDefined)
      JsError("expected an active broker account")
    else
      (json \ "attributes").validate[JsObject].flatMap(attrs => read(json, attrs, "firstName", "lastName", "username"))
  }
}
