package models

import java.time.LocalDateTime
import java.util.UUID

sealed trait AnnotationLike extends UniqueEntity

object AnnotationLike {

  case class Annotation(reportCardEntry: UUID, author: UUID, message: String, lastModified: LocalDateTime, id: UUID)
      extends AnnotationLike

  case class AnnotationAtom(reportCardEntry: UUID, author: User, message: String, lastModified: LocalDateTime, id: UUID)
      extends AnnotationLike

}

case class AnnotationProtocol(reportCardEntry: UUID, author: UUID, message: String)
