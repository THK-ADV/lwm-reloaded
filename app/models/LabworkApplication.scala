package models

import java.time.LocalDateTime
import java.util.UUID

import play.api.libs.functional.syntax._
import play.api.libs.json._
import utils.date.DateTimeJsonFormatter._
import utils.Ops.JsPathX

sealed trait LabworkApplicationLike extends UniqueEntity {
  def lastModified: LocalDateTime
  def labworkId: UUID
}

case class LabworkApplication(
    labwork: UUID,
    applicant: UUID,
    friends: Set[UUID],
    lastModified: LocalDateTime,
    id: UUID = UUID.randomUUID
) extends LabworkApplicationLike {

  override def labworkId: UUID = labwork

  override def equals(obj: Any) =
    obj match {
      case LabworkApplication(l, a, f, _, i) =>
        l == labwork &&
        a == applicant &&
        f == friends &&
        i == id
      case _ => false
    }
}

case class LabworkApplicationAtom(
    labwork: LabworkAtom,
    applicant: User,
    friends: Set[User],
    lastModified: LocalDateTime,
    id: UUID
) extends LabworkApplicationLike {

  override def labworkId: UUID = labwork.id

  override def equals(obj: Any) =
    obj match {
      case LabworkApplicationAtom(l, a, f, _, i) =>
        l == labwork &&
        a == applicant &&
        f == friends &&
        i == id
      case _ => false
    }
}

case class LabworkApplicationProtocol(labwork: UUID, applicant: UUID, friends: Set[UUID])

object LabworkApplication {

  implicit val writes: Writes[LabworkApplication] = Json.writes[LabworkApplication]
}

object LabworkApplicationProtocol {
  implicit val reads: Reads[LabworkApplicationProtocol] = Json.reads[LabworkApplicationProtocol]
}

object LabworkApplicationLike {

  implicit val writes: Writes[LabworkApplicationLike] = {
    case normal: LabworkApplication   => Json.toJson(normal)(using LabworkApplication.writes)
    case atom: LabworkApplicationAtom => Json.toJson(atom)(using LabworkApplicationAtom.writes)
  }
}

object LabworkApplicationAtom {

  implicit val writes: Writes[LabworkApplicationAtom] =
    (JsPath \ "labwork")
      .write[LabworkAtom](using LabworkAtom.writes)
      .and((JsPath \ "applicant").write[User])
      .and((JsPath \ "friends").writeSet[User])
      .and((JsPath \ "lastModified").write[LocalDateTime])
      .and((JsPath \ "id").write[UUID])(Tuple.fromProductTyped[LabworkApplicationAtom])
}
