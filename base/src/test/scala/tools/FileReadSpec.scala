package tools

import java.nio.file.{Files, Path}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** An absent file is an answer; a bug in the read is not swallowed with it (CLAUDE.md, "Errors are seen, calls are total"). */
class FileReadSpec extends AnyFlatSpec with Matchers {

  "a file read" should "be had, and a file the system refuses read as none" in {
    val file = Files.createTempFile("file-read", ".txt")
    try {
      Files.writeString(file, "x")
      FileRead.of(Files.readString(file)) shouldBe Some("x")
    } finally Files.delete(file)
    FileRead.of(Files.readString(Path.of("/nonexistent/file-read.txt"))) shouldBe None
  }

  "anything else the read throws" should "propagate: a bug, not a file that is not there" in {
    an[IllegalStateException] should be thrownBy FileRead.of[String](throw new IllegalStateException("a bug"))
  }
}
