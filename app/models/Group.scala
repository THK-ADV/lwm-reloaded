package models

import java.util.UUID

case class Group(label: String, labwork: UUID, members: Set[UUID], id: UUID = UUID.randomUUID) extends UniqueEntity
