package tools

import testsupport.SourceTrees
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path, Paths}

/**
 * Specs do not wait out time by sleeping, and they share ONE hand-moved clock.
 *
 * The class of failure: about ten specs slept and then asserted — 100 ms "to let the stream
 * start", 150 ms "for the reaper to block", 1100 ms past a one-second `Last-Modified`, 5 ms past
 * a 1 ms lease. Under load a sleep is too short and the spec flakes; when the code is merely slow
 * the "nothing happened yet" assertion passes without testing anything. The repair is always one
 * of: a [[MutableClock]] the code under test reads (a TTL, an age, a stamp), a [[ManualScheduler]]
 * it schedules on (a delay or a period, stepped with `advance`), a latch/counter it signals (a
 * thread reached a point), or [[Eventually]] (a condition that will come true).
 *
 * Rules, each naming file:line:
 *
 *  1. No `Await.ready`/`result` bounded by a sub-second literal (a timed window, not a timeout), outside the allowlist.
 *     A `Thread.sleep` / `TimeUnit.X.sleep(…)` is THE ONE SLEEP RULE's (scripts/nosync-report,
 *     test/resources/sleep-exceptions.tsv, since 2026-12-02): every tree, programs too, each sleeping file a dated row.
 *  2. No test-side `extends Clock` except testkit's [[MutableClock]] — five specs had each grown a
 *     private copy of it.
 *
 * Runnable programs under the test trees (a non-spec file with `def main`, `ScalaSourceScan.isProgram`)
 * stay exempt, on purpose. The failure this lint prevents is an ASSERTION that rides on a sleep having
 * been long enough — flaky under load, vacuous when the code is merely slow. A program asserts nothing:
 * each of its sleeps (2026-10-15: a GC settle before a heap reading in two benches, Chrome's paint
 * settle in the screenshot tools, IdentitySlice's server poll, a retry back-off handed to a live
 * TmdbClient) waits on the live world while an operator watches, and the one MutableClock /
 * ManualScheduler / latch repair has nothing to step there. The exemption is per FILE, so it would
 * also cover a sleep inside the pure functions a program's spec calls (BuildHardClusters, GateReport,
 * IdentityRefit, SuspectTakesMeasure keep their logic beside their `main`); none of those sleeps, and
 * one that needs pacing takes it as a parameter (the `retrySleep: Long => Unit` shape) so its spec
 * passes a no-op. Requiring an injected `sleep` in every `main` would add a seam no caller ever swaps.
 */
class NoSleepInTestsSpec extends AnyFlatSpec with Matchers {

  import ScalaSourceScan.{TestRoots, argumentsAt, codeOf, isProgram, scalaFiles, topLevelParts}

  private val SelfTest = "its self-test feeds the matcher these shapes as string literals"

  /** Why a file may still open a sub-second Await window (its sleeps are the sleep rule's: sleep-exceptions.tsv). */
  private val Allowlist: Map[String, String] = Map(
    "worker/src/test/scala/tools/NoSleepInTestsSpec.scala" -> SelfTest)

  /** Files whose own `extends Clock` is allowed, and why. */
  private val ClockAllowlist: Map[String, String] = Map(
    "testkit/src/main/scala/tools/MutableClock.scala"     -> "the one shared hand-moved clock",
    "worker/src/test/scala/tools/NoSleepInTestsSpec.scala" -> SelfTest)

  private val AwaitCall   = """\bAwait\.(?:ready|result)\(""".r
  private val SubSecond   =
    """^\s*(?:\d[\d_]*\s*\.?\s*(?:nanos?|nanoseconds?|micros?|microseconds?|millis?|milliseconds?)\b|Duration\(\s*\d+\s*,\s*(?:"(?:ms|millis|milliseconds|nanos)"|(?:\w+\.)?(?:MILLISECONDS|NANOSECONDS|MICROSECONDS)))""".r
  private val ClockSubclass = """\bextends\s+(?:java\.time\.)?Clock\b""".r

  /** The 1-based lines of `src` (comment-free) holding a sleep or a sub-second Await window. */
  private[tools] def sleepLines(src: String): Seq[Int] = {
    def lineOf(at: Int) = src.substring(0, at).count(_ == '\n') + 1
    val windows = AwaitCall.findAllMatchIn(src).collect {
      case m if topLevelParts(argumentsAt(src, m.end - 1)).lastOption.exists(SubSecond.findFirstIn(_).isDefined) => lineOf(m.start)
    }
    windows.toSeq.distinct.sorted
  }

  private def clockLines(src: String): Seq[Int] =
    ClockSubclass.findAllMatchIn(src).map(m => src.substring(0, m.start).count(_ == '\n') + 1).toSeq

  private lazy val sources: Seq[(Path, String)] =
    scalaFiles(TestRoots).filterNot(isProgram).map(p => p -> codeOf(p))

  private def offenders(lines: String => Seq[Int], allow: Map[String, String]): Seq[String] =
    ScalaSourceScan.offenders(sources, lines, allow)

  "the window matcher" should "catch every sub-second Await window and pass the waits that are not timing" in {
    sleepLines("Thread.sleep(100)") shouldBe empty                     // the sleep rule's (sleep-exceptions.tsv)
    sleepLines("Await.ready(f, 50.millis)") shouldBe Seq(1)
    sleepLines("Await.result(\n  f,\n  Duration(200, MILLISECONDS))") shouldBe Seq(1)
    sleepLines("Await.result(f, 5.seconds)") shouldBe empty            // a timeout, not a window
    sleepLines("Await.ready(Future.sequence(Seq(a, b)), Duration.Inf)") shouldBe empty
    sleepLines("retrySleep: Long => Unit = Thread.sleep,") shouldBe empty   // a seam default, not a call
    sleepLines("latch.await(5, TimeUnit.SECONDS)") shouldBe empty
  }

  "test sources" should "not open sub-second Await windows outside the allowlist" in {
    sources.size should be > 100
    val found = offenders(sleepLines, Allowlist)
    withClue("These test lines wait out time. Step a tools.MutableClock / tools.ManualScheduler the code reads, " +
      "wait on a latch or counter it signals, or poll a condition with tools.Eventually — or allowlist the " +
      "file with a reason:\n" + found.mkString("\n") + "\n") {
      found shouldBe empty
    }
  }

  it should "keep every allowlist entry pointing at a file that still opens a window" in {
    val stale = Allowlist.keys.toSeq.sorted.filterNot { file =>
      val path = Paths.get(file)
      Files.exists(path) && sleepLines(codeOf(path)).nonEmpty
    }
    withClue("Allowlisted but no longer opening a window — drop the entry (the backlog only shrinks):\n" + stale.mkString("\n") + "\n") {
      stale shouldBe empty
    }
  }

  "test sources" should "move time with the one shared MutableClock, not a private Clock subclass" in {
    clockLines("private final class StepClock(var now: Instant) extends Clock {") shouldBe Seq(1)
    clockLines("final class Ticking extends java.time.Clock") shouldBe Seq(1)
    clockLines("val clock: Clock = Clock.fixed(t, UTC)") shouldBe empty
    val found = offenders(clockLines, ClockAllowlist)
    withClue("Use tools.MutableClock (advance / setTo / ticker) instead:\n" + found.mkString("\n") + "\n")(found shouldBe empty)
    ClockAllowlist.keys.foreach(file => clockLines(codeOf(Paths.get(file))) should not be empty)
  }

  "the stepped-time doubles" should "exist once, in testkit" in {
    Seq("MutableClock", "ManualScheduler").foreach { name =>
      val declaring = sources.collect { case (p, src) if s"""\\bclass\\s+$name\\b""".r.findFirstIn(src).isDefined => p.toString }
      declaring shouldBe Seq(SourceTrees("testkit/src/main/scala/tools").file(s"$name.scala").toString)
    }
  }
}
