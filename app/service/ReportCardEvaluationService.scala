package service

import java.util.UUID

import database.ReportCardEvaluationDb
import models.ReportCardEntryType

object ReportCardEvaluationService {

  lazy val FastForwardValue: Int = 3201 // this value indicates a positive evaluation witch was granted explicitly

  lazy val FireValue: Int = 3207 // this value indicates a negative evaluation witch was granted explicitly

  def fastForwardStudent(student: UUID, labwork: UUID): List[ReportCardEvaluationDb] =
    explicitly(student, labwork, passed = true, FastForwardValue)

  def fireStudent(student: UUID, labwork: UUID): List[ReportCardEvaluationDb] =
    explicitly(student, labwork, passed = false, FireValue)

  private def explicitly(student: UUID, labwork: UUID, passed: Boolean, value: Int) =
    ReportCardEntryType.all.toList.map(t => ReportCardEvaluationDb(student, labwork, t.entryType, passed, value))
}
