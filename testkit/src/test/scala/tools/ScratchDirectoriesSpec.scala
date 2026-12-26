package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.{Args, Reporter}

import java.nio.file.{Files, Path}

/** A suite's temp paths go when it ends — passed or failed. */
class ScratchDirectoriesSpec extends AnyFlatSpec with Matchers {

  private val quiet: Reporter = _ => ()

  /** A suite whose tests make paths in the constructor and in a test, the last test failing. */
  private final class Inner extends AnyFlatSpec with ScratchDirectories {
    val shared: Path        = tempDirectory("scratch-directories-shared")
    var made: Seq[Path]     = Seq(shared)
    "one" should "make a directory and a file" in {
      made ++= Seq(tempDirectory("scratch-directories-test"), tempFile("scratch-directories-test", ".txt"))
      Files.writeString(made.head.resolve("f"), "x")
      Files.exists(shared) shouldBe true
    }
    it should "fail" in fail("on purpose")
  }

  "a suite" should "delete every path it made when it ends, though a test failed" in {
    val inner = new Inner
    inner.run(None, Args(quiet)).succeeds() shouldBe false
    inner.made should have size 3
    inner.made.filter(Files.exists(_)) shouldBe empty
  }
}
