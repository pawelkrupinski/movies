package testsupport

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ScratchDirectories

import java.nio.file.{Files, Path}

class RepositoryFilesSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  private def write(root: Path, relative: String): Path = {
    val file = root.resolve(relative)
    Files.createDirectories(file.getParent)
    Files.writeString(file, "")
  }

  "The repository walk" should "find the wanted files, sorted, outside the skipped directories" in {
    val root = tempDirectory("repository-files")
    Seq("b/B.scala", "a/A.scala", "a/notes.md", "worker/target/classes/C.scala", "node_modules/D.scala").foreach(write(root, _))
    RepositoryFiles.under(root)(_.toString.endsWith(".scala")).map(root.relativize(_).toString) shouldBe Seq("a/A.scala", "b/B.scala")
  }

  // Main #4318: a walk that enters `target` and filters afterwards fails when the build changes it
  it should "read nothing inside a skipped directory" in {
    val root    = tempDirectory("repository-files")
    val classes = Files.createDirectories(root.resolve("worker/target/classes"))
    val source  = write(root, "worker/A.scala")
    classes.toFile.setReadable(false)
    try RepositoryFiles.under(root)(_ => true) shouldBe Seq(source)
    finally classes.toFile.setReadable(true)
  }

  it should "walk a root that is itself named as a skipped directory" in {
    val file = write(tempDirectory("repository-files"), "target/A.scala")
    RepositoryFiles.under(file.getParent)(_ => true) shouldBe Seq(file)
  }

  it should "pass over a file that vanishes between its listing and its reading" in {
    val root  = tempDirectory("repository-files")
    val files = Seq("a", "b", "c").map(write(root, _))
    // the first file visited takes the others, already listed, away
    val found = RepositoryFiles.under(root) { visited =>
      files.filterNot(_ == visited).foreach(Files.deleteIfExists)
      true
    }
    found should have size 1
  }
}
