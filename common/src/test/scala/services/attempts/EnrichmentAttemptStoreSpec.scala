package services.attempts

import models.{AttemptOutcome, EnrichmentAttempt}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant

/** The last attempt of each (source, film) fetch: kept by key, read by a known set of keys, a failure worded by what threw. */
class EnrichmentAttemptStoreSpec extends AnyFlatSpec with Matchers {

  private val at = Instant.parse("2026-10-01T10:00:00Z")

  "The attempts store" should "keep the last attempt of a key and read only the keys asked for" in {
    val store   = new InMemoryEnrichmentAttemptStore
    val changed = EnrichmentAttempt(at, 120L, AttemptOutcome.Changed("7.4"))
    store.record("imdb|tmdb:1", changed)
    store.record("imdb|tmdb:2", EnrichmentAttempt(at, 90L, AttemptOutcome.Unchanged))
    store.record("imdb|tmdb:1", changed.copy(durationMs = 130L))

    store.forKeys(Seq("imdb|tmdb:1")).view.mapValues(_.durationMs).toMap shouldBe Map("imdb|tmdb:1" -> 130L)
    store.forKeys(Nil) shouldBe Map.empty
    store.all().map(_._1).toSet shouldBe Set("imdb|tmdb:1", "imdb|tmdb:2")
  }

  it should "hold nothing sweepable where it keeps no rows' stamps, and the no-op store drops what it is given" in {
    EnrichmentAttemptStore.NoOp.retention.stampedBefore(at) shouldBe Nil
    EnrichmentAttemptStore.NoOp.retention.deleteIfStill(Seq("k" -> at)) shouldBe 0
    noException should be thrownBy EnrichmentAttemptStore.NoOp.record("imdb|tmdb:1", EnrichmentAttempt(at, 1L, AttemptOutcome.Unchanged))
    EnrichmentAttemptReader.empty.forKeys(Seq("imdb|tmdb:1")) shouldBe Map.empty
  }

  "A failed attempt" should "name the exception type, with its message when it has one, cut to the length a page can show" in {
    AttemptOutcome.failed(new IllegalStateException("boom ")) shouldBe AttemptOutcome.Failed("IllegalStateException: boom")
    AttemptOutcome.failed(new IllegalStateException()) shouldBe AttemptOutcome.Failed("IllegalStateException")
    val long = AttemptOutcome.failed(new IllegalStateException("x" * 500))
    long.message.length shouldBe 300
    long.message should endWith("…")
  }
}
