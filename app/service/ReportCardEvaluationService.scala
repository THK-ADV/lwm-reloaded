package service

import java.time.LocalDateTime
import java.util.UUID

import models._

object ReportCardEvaluationService {

  lazy val FastForwardValue: Int = 3201 // this value indicates a positive evaluation witch was granted explicitly

  lazy val FireValue: Int = 3207 // this value indicates a negative evaluation witch was granted explicitly

  private def freshEval(
      student: UUID,
      labwork: UUID
  )(entryType: String, boolean: Boolean, int: Int): ReportCardEvaluation =
    ReportCardEvaluation(student, labwork, entryType, boolean, int, LocalDateTime.now)

  def fastForwardStudent(student: UUID, labwork: UUID): List[ReportCardEvaluation] =
    ReportCardEntryType.all.map(t => freshEval(student, labwork)(t.entryType, boolean = true, FastForwardValue)).toList

  def fireStudent(student: UUID, labwork: UUID): List[ReportCardEvaluation] =
    ReportCardEntryType.all.map(t => freshEval(student, labwork)(t.entryType, boolean = false, FireValue)).toList
}
