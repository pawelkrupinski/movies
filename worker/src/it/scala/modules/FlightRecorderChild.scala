package modules

import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import settings.HeapDumpDirectory

/**
 * A real flight recording, made in a JVM of its own ([[FlightRecorderIntegrationSpec]] starts it through
 * `tools.ChildJvm`). Never in a spec's shared JVM: a recording turns on the JDK's recorder for the whole process, and a
 * write that recorder cannot finish aborts the process outright (`guarantee(successful_write)` in `JfrStorage::write`,
 * Main #3471), taking every suite running beside it down with it.
 *
 * Prints `first=<file>`, `second=<answer>` and `size=<bytes>` for the spec to read.
 */
object FlightRecorderChild {
  def main(args: Array[String]): Unit = {
    val recorder = new JfrFlightRecorder(HeapDumpDirectory(Path.of(args(0))), clock = tools.SpecClock.Pinned)
    // Long enough that the second ask lands while it runs on any machine — a one-second recording had ended on a loaded
    // laptop before the second ask — then ended by hand, which writes the file as its own end would.
    val file = recorder.record(10.minutes).fold(refused => sys.error(s"the first recording was refused: $refused"), Path.of(_))
    println(s"first=$file")
    println(s"second=${recorder.record(1.second)}")
    jdk.jfr.FlightRecorder.getFlightRecorder.getRecordings.forEach(r => if r.getName == "kinowo-worker-profile" then r.stop())
    tools.Eventually.poll(pollMs = 200)(Files.exists(file) && Files.size(file) > 0)
    println(s"size=${if Files.exists(file) then Files.size(file) else 0L}")
  }
}
