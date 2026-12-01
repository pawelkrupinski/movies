package controllers

import java.nio.file.Files
import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.Mode
import play.api.test.{FakeRequest, Helpers}
import services.review.{ReviewAnswer, ReviewAnswerStore, ReviewAnswers}
import tools.{MutableClock, SpecTimeouts}

/** The labels export takes turns: two exports never write the judgements file at once. */
class ReviewAnswerControllerSpec extends AnyFlatSpec with Matchers {

  "exportLabels" should "run one export at a time, the second waiting for the first's file write" in {
    val reading, release = new CountDownLatch(1)
    val active           = new AtomicInteger
    val overlapped       = new AtomicInteger
    val store = new ReviewAnswerStore {
      def append(answer: ReviewAnswer): Unit = ()
      def all(): Seq[ReviewAnswer] = {
        if (active.incrementAndGet() > 1) overlapped.incrementAndGet()
        reading.countDown()
        release.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
        active.decrementAndGet(); Seq.empty
      }
    }
    val labels     = Files.createTempFile("labels", ".tsv")
    val controller = new ReviewAnswerController(Helpers.stubControllerComponents(), Mode.Dev, Map.empty, new ReviewAnswers(store),
      labels, new MutableClock(java.time.Instant.parse("2026-12-01T10:00:00Z")))
    val pool = Executors.newFixedThreadPool(2)
    try {
      val first = pool.submit[Unit](() => { controller.exportLabels()(FakeRequest()); () })
      reading.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
      val second = pool.submit[Unit](() => { controller.exportLabels()(FakeRequest()); () })
      release.countDown()
      first.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS); second.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
      overlapped.get shouldBe 0
    } finally { release.countDown(); pool.shutdownNow(); Files.deleteIfExists(labels); () }
  }
}
