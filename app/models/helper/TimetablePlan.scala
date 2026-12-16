package models.helper

import java.time.LocalDate

import models.TimetableEntry
import utils.date.DateTimeOps.Interval

/** What a schedule is generated from: the weekly slots, the first week and the blocked times. */
case class TimetablePlan(start: LocalDate, entries: Vector[TimetableEntry], blocked: Vector[Interval])
