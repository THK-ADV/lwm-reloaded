package base

import java.io.File

import scala.io.Codec
import scala.util.Try

import org.apache.commons.io.FileUtils

trait FileSpec { self: TestBaseDefinition =>

  def readTestResourceFile(filename: String) =
    Try(new File(s"test/res/$filename"))
      .map(f => FileUtils.readFileToString(f, Codec.UTF8.charSet))
      .success
      .value
}
