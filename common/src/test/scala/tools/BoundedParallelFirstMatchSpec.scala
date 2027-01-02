package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

class BoundedParallelFirstMatchSpec extends AnyFlatSpec with Matchers {

  "firstMatch" should "return None for an empty candidate list" in {
    BoundedParallel.firstMatch("t", Seq.empty[Int])(_ => Some("x")) shouldBe None
  }

  it should "return the first candidate (by priority order) that matches" in {
    BoundedParallel.firstMatch("t", Seq(1, 2, 3)) { c =>
      if c == 2 then Some(s"matched-$c") else None
    } shouldBe Some("matched-2")
  }

  it should "return None when no candidate matches" in {
    BoundedParallel.firstMatch("t", Seq(1, 2, 3))(_ => None) shouldBe None
  }

  // The whole point: N candidates run CONCURRENTLY. Each probe arrives at an
  // N-party latch and waits for the others there, so every probe gets through
  // only if all N are in flight at once; run one at a time, the first would
  // stall on the latch until the timeout. Structural, so no wall-clock
  // ceiling for a loaded CI machine to blow (the old "< 300ms" check measured
  // 1084ms mid-testUnit on 2026-09-26 and failed while the code was fine).
  it should "run every candidate's probe concurrently rather than one at a time" in {
    val candidates = 1 to 4
    val allInFlight = new java.util.concurrent.CountDownLatch(candidates.size)
    val metAll = new java.util.concurrent.atomic.AtomicInteger(0)
    BoundedParallel.firstMatch("t", candidates.toSeq) { _ =>
      allInFlight.countDown()
      if allInFlight.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) then metAll.incrementAndGet()
      None
    }
    metAll.get shouldBe candidates.size
  }

  // The correctness guarantee BoundedParallel exists for: a candidate
  // that answers FASTER must never win over an earlier-priority candidate that
  // is merely slower to answer — mirrors MetacriticClientSpec's "Odyssey"
  // regression, where the wrong-film bare slug would 200 just as readily as
  // the right year-suffixed one.
  // "Slower" by construction, not by a fixed sleep: the correct candidate answers only once
  // the wrong one already has.
  it should "let priority order decide the winner, never response speed" in {
    val wrongAnswered = new java.util.concurrent.CountDownLatch(1)
    val winner = BoundedParallel.firstMatch("t", Seq("slow-correct", "fast-wrong")) {
      case "slow-correct" => wrongAnswered.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS); Some("correct")
      case "fast-wrong"   => wrongAnswered.countDown(); Some("wrong")
      case other          => fail(s"unexpected candidate $other")
    }
    thePoint {
      winner shouldBe Some("correct")
    }
  }

  // A hard failure (a block/throttle/5xx, not an absence — see ReadOutcome)
  // must propagate once its candidate's turn comes, exactly as a sequential
  // probe would abort there — even though a LOWER-priority candidate's future
  // may already have completed with what looks like a match.
  it should "propagate an earlier candidate's failure rather than let a later candidate's match win" in {
    val boom = new RuntimeException("HTTP 503")
    val thrown = intercept[RuntimeException] {
      BoundedParallel.firstMatch("t", Seq("fails", "would-match")) {
        case "fails"       => throw boom
        case "would-match" => Some("should never be seen")
        case other         => fail(s"unexpected candidate $other")
      }
    }
    thePoint {
      thrown shouldBe boom
    }
  }

  // `maxConcurrent` bounds how many probes are ever IN FLIGHT at once — a poster
  // fallback race holds a full image download + decode per candidate, so an
  // unbounded fan-out multiplies peak memory by the candidate count (web-pl's
  // OOM kills, 2026-09-17: BoundedParallel racing all 5 poster
  // fallbacks at once). Batching into rounds trades some latency for a hard
  // cap on concurrent memory.
  it should "cap concurrent probes at maxConcurrent, running the rest in later rounds" in {
    // Counted, not timed: the peak number of probes in flight at once. A round's
    // two probes meet at a 2-party barrier, so they are provably in flight
    // together; a cap that let more through would push the peak past 2. (A
    // wall-clock bound here failed under a loaded testUnit, as the unbounded
    // case's did.)
    val inFlight = new java.util.concurrent.atomic.AtomicInteger(0)
    val peak     = new java.util.concurrent.atomic.AtomicInteger(0)
    val ran      = new java.util.concurrent.atomic.AtomicInteger(0)
    val pair     = new java.util.concurrent.CyclicBarrier(2)
    BoundedParallel.firstMatch("t", (1 to 4).toSeq, maxConcurrent = 2) { _ =>
      peak.accumulateAndGet(inFlight.incrementAndGet(), math.max)
      pair.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)
      inFlight.decrementAndGet(); ran.incrementAndGet()
      None
    }
    ran.get  shouldBe 4
    peak.get shouldBe 2
  }

  it should "still return the highest-priority match across round boundaries" in {
    val result = BoundedParallel.firstMatch("t", Seq(1, 2, 3, 4), maxConcurrent = 2) { c =>
      if c == 3 then Some(s"matched-$c") else None
    }
    result shouldBe Some("matched-3")
  }

  it should "treat an unspecified maxConcurrent exactly as before (one unbounded round)" in {
    BoundedParallel.firstMatch("t", Seq(1, 2, 3)) { c =>
      if c == 2 then Some(s"matched-$c") else None
    } shouldBe Some("matched-2")
  }

  it should "interrupt the probes still running once it has its answer, not leave them to finish after it returns" in {
    val bound       = SpecTimeouts.Io.toMillis
    val started     = new java.util.concurrent.CountDownLatch(1)
    val interrupted = new java.util.concurrent.CountDownLatch(1)
    val result = BoundedParallel.firstMatch("t", Seq(1, 2)) { c =>
      if c == 1 then { started.await(bound, java.util.concurrent.TimeUnit.MILLISECONDS); Some("first") }
      else {
        started.countDown()
        try { new java.util.concurrent.CountDownLatch(1).await(bound, java.util.concurrent.TimeUnit.MILLISECONDS); None }
        catch { case e: InterruptedException => interrupted.countDown(); throw e }
      }
    }
    result shouldBe Some("first")
    interrupted.await(bound, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
  }

  // A Scala Future completes on a NonFatal throw only: the probe's thread ended and the call waited for ever on it.
  it should "fail when a probe is cut short by an interrupt or a fatal error, never wait for it for ever" in {
    Seq(new InterruptedException("stopped"), new LinkageError("stale class")).foreach { cut =>
      val call = DedicatedThreads.future(BoundedParallel.firstMatch[Int, Int]("t", Seq(1))(_ => throw cut))
      val thrown = intercept[java.util.concurrent.ExecutionException](scala.concurrent.Await.result(call, SpecTimeouts.Io))
      thrown.getCause shouldBe cut
    }
  }

  // The winner is the caller's the moment it is known: a losing probe that ignores its interrupt holds nobody.
  it should "answer without waiting for a losing probe that ignores its interrupt" in {
    val release = new java.util.concurrent.CompletableFuture[Unit]()
    val loserEnded = new java.util.concurrent.atomic.AtomicBoolean(false)
    release.completeOnTimeout((), SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)
    val winner = BoundedParallel.firstMatch("t", Seq("match", "deaf")) {
      case "match" => Some("matched")
      case _       => release.join(); loserEnded.set(true); None
    }
    val endedBeforeTheAnswer = loserEnded.get
    release.complete(())
    thePoint {
      winner shouldBe Some("matched")
      endedBeforeTheAnswer shouldBe false
    }
  }
}
