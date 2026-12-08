package modules

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import tools.ScratchDirectories

/** `JfrFlightRecorder` recording for real, in a JVM of its own ([[FlightRecorderChild]] says why never in this one). */
class FlightRecorderIntegrationSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  private lazy val harness = settings.HarnessConfiguration.resolve()

  "JfrFlightRecorder" should "write its recording when it ends, and refuse a second while it runs" in {
    val directory      = tempDirectory("profile")
    val (exit, output) = tools.ChildJvm(harness).run("modules.FlightRecorderChild", Seq(directory.toString))
    withClue(s"the recording JVM said:\n$output") {
      exit shouldBe 0
      output should include(s"first=${directory.resolve("profile-20260907-000000.jfr")}")
      output should include("second=Left(a recording is already running)")
      output.linesIterator.collectFirst { case s"size=$bytes" => bytes.toLong }.getOrElse(0L) should be > 0L
    }
  }
}
