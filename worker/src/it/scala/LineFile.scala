package integration

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** A text file of a header line and a line a row, as the corpus programs write their reports. */
object LineFile {
  def write(path: Path, header: String, lines: Seq[String]): Unit = {
    Files.writeString(path, (header +: lines).mkString("", "\n", "\n"), StandardCharsets.UTF_8)
    ()
  }
}
