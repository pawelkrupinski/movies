package services.movies

import java.time.Duration
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}

import models.{Cinema, FilmId, StoredMovieRecord}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{ChangeStreamLiveness, LogCapture, ReadFailure, ReadOutcome, SpecTimeouts}

/** A film whose re-read fails, and the late re-reads that follow it: its events stay unacknowledged until a read answers, the
 *  retry defers to a re-read already pending, and a closed stream retries no more. Every clock and scheduler is stepped by hand. */
class MovieChangeApplyRereadSpec extends AnyFlatSpec with Matchers {

  private val loggerName = "services.movies.MovieChangeApply"
  private val down       = ReadOutcome.Failed(ReadFailure.Thrown(new IllegalStateException("down")))

  /** A re-read that fails until `answering` is set. */
  private def rereadWhen(answering: AtomicBoolean): FilmId => ReadOutcome[StoredMovieRecord] =
    id => if answering.get then ReadOutcome.Answered(MovieChangeApplyRig.film(id)) else down

  private def retryAfter(rig: MovieChangeApplyRig, millis: Long): Unit = {
    rig.retries.advance(Duration.ofMillis(millis))
    rig.settled() shouldBe true
    ()
  }

  "an event whose film cannot be re-read" should "log the failure at ERROR once, stay unacknowledged, and be applied by the retry that answers" in {
    val answering = new AtomicBoolean(false)
    val acked     = new AtomicInteger(0)
    val rig       = new MovieChangeApplyRig(rereadWhen(answering), debounce = None)
    try {
      val errors = LogCapture.errors(loggerName) {
        rig.request("f", () => { acked.incrementAndGet(); () }) shouldBe true
        rig.settled() shouldBe true
      }
      errors shouldBe Seq(s"MovieRepository change stream (${ChangeStreamLiveness.Movies}): re-reading f failed — its change is NOT applied yet, " +
        "and this cursor's resume position stays before it until it is, so a restart replays it.")
      acked.get shouldBe 0

      retryAfter(rig, 100L)   // the first quick retry: still down
      acked.get shouldBe 0

      answering.set(true)
      retryAfter(rig, 200L)   // the second: answers
      acked.get shouldBe 1
    } finally rig.close()
  }

  it should "be retried after a re-read already pending for the film, which serves it" in {
    val answering = new AtomicBoolean(false)
    val acked     = new AtomicInteger(0)
    val rig       = new MovieChangeApplyRig(rereadWhen(answering))
    try {
      rig.request("f", () => { acked.incrementAndGet(); () }) shouldBe true
      rig.apply.releaseHeld()
      rig.settled() shouldBe true
      acked.get shouldBe 0

      rig.request("f", () => { acked.incrementAndGet(); () }) shouldBe true   // the film's next re-read, held by the debounce
      rig.retries.advance(Duration.ofMillis(100L))                            // the retry finds it pending and waits again
      rig.settled() shouldBe true
      rig.retries.pendingDueMillis should have size 1

      answering.set(true)
      rig.apply.releaseHeld()
      rig.settled() shouldBe true
      acked.get shouldBe 2
    } finally rig.close()
  }

  it should "not be retried once the stream has stopped its retries" in {
    val rig = new MovieChangeApplyRig(_ => down, debounce = None)
    try {
      rig.apply.stopRetries()
      rig.request("f", () => ()) shouldBe true
      rig.settled() shouldBe true
      rig.retries.pendingDueMillis shouldBe empty
    } finally rig.close()
  }

  "an event held by a debounce whose timer is shut down" should "be applied at once, not lost" in {
    val acked = new AtomicInteger(0)
    val rig   = new MovieChangeApplyRig()
    try {
      rig.scheduler.shutdownNow()
      rig.request("f", () => { acked.incrementAndGet(); () }) shouldBe true
      rig.settled() shouldBe true
      acked.get shouldBe 1
    } finally rig.close()
  }

  "a delete's barrier" should "leave a held re-read alone, and take a queued one out so the next event opens its own" in {
    val rig = new MovieChangeApplyRig()
    try {
      rig.request("held", () => ()) shouldBe true
      rig.apply.barrier(FilmId("held"))
      rig.apply.held shouldBe 1

      val inside  = new CountDownLatch(1)
      val release = new CountDownLatch(1)
      val blocked = new MovieChangeApplyRig(id => { inside.countDown(); release.await(SpecTimeouts.Io.toSeconds, TimeUnit.SECONDS); ReadOutcome.Answered(MovieChangeApplyRig.film(id)) }, debounce = None)
      try {
        blocked.request("busy", () => ()) shouldBe true
        inside.await(SpecTimeouts.Io.toSeconds, TimeUnit.SECONDS) shouldBe true       // the apply thread is inside `busy`'s read
        blocked.request("queued", () => ()) shouldBe true                              // handed to the apply thread, waiting behind it
        blocked.request("queued", () => ()) shouldBe false                             // rides it
        blocked.apply.barrier(FilmId("queued"))
        blocked.request("queued", () => ()) shouldBe true                              // opens its own, after the delete
      } finally { release.countDown(); blocked.close() }
    } finally rig.close()
  }

  "a change confined to venues" should "be read whole when it touches too many, and when its film is failing" in {
    val answering = new AtomicBoolean(true)
    val venueReads = new AtomicInteger(0)
    val rig = new MovieChangeApplyRig(rereadWhen(answering), readVenues = Some((_, _) => { venueReads.incrementAndGet(); None }))
    try {
      val cinemas = Cinema.all.toSeq
      cinemas.take(MovieChangeApply.MaxVenuesApplied + 1).foreach(c => rig.request("wide", () => (), venue = Some(c), cursor = ChangeStreamLiveness.Screenings))
      rig.apply.releaseHeld()
      rig.settled() shouldBe true
      venueReads.get shouldBe 0

      rig.request("one", () => (), venue = cinemas.headOption, cursor = ChangeStreamLiveness.Screenings)
      rig.apply.releaseHeld()
      rig.settled() shouldBe true
      venueReads.get shouldBe 1                                                 // the control: one venue at a healthy film is read alone

      answering.set(false)
      rig.request("one", () => ())                                              // the film's whole re-read fails
      rig.apply.releaseHeld()
      rig.settled() shouldBe true
      rig.request("one", () => (), venue = cinemas.headOption, cursor = ChangeStreamLiveness.Screenings)
      rig.apply.releaseHeld()
      rig.settled() shouldBe true
      venueReads.get shouldBe 1                                                 // a failing film's venue change is left to its whole retry
    } finally rig.close()
  }

  "the delay before a failing film is read again" should "stop growing once it has failed twenty times past the quick retries" in {
    MovieChangeApply.rereadDelay(MovieChangeApply.RereadAttempts + 20, 1_000L) shouldBe MovieChangeApply.RereadRetryMaxMillis
    MovieChangeApply.rereadDelay(MovieChangeApply.RereadAttempts + 2, 1_000L) shouldBe 4_000L
  }

  "the default schedulers" should "each be a scheduler of its own, shut down by whoever takes it" in {
    val schedulers = Seq(MovieChangeApply.DebounceScheduler(), MovieChangeApply.RetryScheduler())
    schedulers.foreach(_.shutdownNow())
    schedulers.map(_.isShutdown) shouldBe Seq(true, true)
  }
}
