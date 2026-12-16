package service

import javax.inject.Inject

import dao.AssignmentEntryDao

trait AssignmentEntryService {
  def dao: AssignmentEntryDao
}

final class AssignmentEntryServiceImpl @Inject() (val dao: AssignmentEntryDao) extends AssignmentEntryService
