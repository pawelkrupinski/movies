package services.review

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** The review pages' files as read: the labels file, the agents' candidates, the judge cards and the export's
 *  used-until mark. A file not there is none: to every reader an absent file is an empty one. */
object ReviewFiles {
  /** The file's text, none when it is not there. */
  def text(path: Path): Option[String] = Option.when(Files.exists(path))(Files.readString(path, StandardCharsets.UTF_8))

  /** The file's lines, none when it is not there. */
  def lines(path: Path): Seq[String] = text(path).fold(Seq.empty[String])(_.linesIterator.toSeq)
}
