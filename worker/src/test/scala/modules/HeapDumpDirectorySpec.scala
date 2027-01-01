package modules

import java.nio.file.Files

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import settings.HeapDumpDirectory

/** The boot step that makes the heap-dump volume's directory: created with its parents, and a failure is logged, not thrown. */
class HeapDumpDirectorySpec extends AnyFlatSpec with Matchers with tools.ScratchDirectories {

  "ensureHeapDumpDirectory" should "create the directory with its parents" in {
    val root = tempDirectory("heapdumps")
    val dir  = root.resolve("a/b")
    WorkerMain.ensureHeapDumpDirectory(HeapDumpDirectory(dir))
    Files.isDirectory(dir) shouldBe true
  }

  it should "not throw when the directory cannot be made" in {
    val file = tempFile("heapdumps", ".file")
    noException should be thrownBy WorkerMain.ensureHeapDumpDirectory(HeapDumpDirectory(file.resolve("x")))
  }
}
