package service.backup

import java.io.File

import scala.concurrent.Future

trait BackupService {

  /** Writes one JSON file per kind of entity into a new folder and returns the files. */
  def backup(rootFolder: File, shouldOverride: Boolean): Future[Vector[File]]
}
