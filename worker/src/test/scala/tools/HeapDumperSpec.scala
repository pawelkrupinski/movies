package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * A dump's file name is the only thing the node's heap-dump timer sees, and its report
 * (infra/nix/files/heap-dumps.sh) leaves `requested-*` out of the newest-death time that
 * HeapDumpWritten alerts on. So the name must say WHY the dump was taken: a watchdog
 * catching a wedged JVM is a death, a POST /heapdump is somebody looking.
 */
class HeapDumperSpec extends AnyFlatSpec with Matchers {

  "HeapDumper.fileName" should "name the liveness watchdog's dump as a wedge" in {
    HeapDumper.fileName(HeapDumper.Wedged, 1790687125837L) shouldBe "wedge-1790687125837.hprof"
  }

  it should "name an on-demand dump as requested, the prefix the node's report excludes" in {
    HeapDumper.fileName(HeapDumper.Requested, 1790703766304L) shouldBe "requested-1790703766304.hprof"
  }

  // ERROR: the node restarts without the evidence it wanted; someone must know (WorkerErrorLogRate counts this line).
  "a dump whose directory cannot be made" should "log its failure at ERROR and return None" in {
    val blocker = java.nio.file.Files.createTempFile("heap-dump-blocker", ".txt")
    try {
      val directory = blocker.resolve("dumps") // under a regular file: createDirectories fails
      val errors = LogCapture.errorsThisThread(HeapDumper.getClass.getName.stripSuffix("$")) {
        HeapDumper.dump(directory, HeapDumper.Requested, SpecClock.Pinned) shouldBe None
      }
      errors should have size 1
      errors.head should startWith (s"HeapDumper: heap dump to $directory failed (")
    } finally java.nio.file.Files.deleteIfExists(blocker)
  }
}
