package services.tasks

import models.FreshnessKind
import models.{CacheKey, ImdbId, TmdbId}

import models.TaskType


import services.movies.SingleCountryNormalizer.titleNormalizer

import models.{Country, MovieRecord}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.freshness.InMemoryFreshnessStore

import java.time.Instant
import scala.concurrent.duration._
import tools.ThePoint.thePoint

class RatingEnqueuerSpec extends AnyFlatSpec with Matchers {

  private val now = Instant.parse("2026-07-06T00:00:00Z")

  /** A film with both ids, so due at all four rating sites. */
  private val row = MovieRecord(imdbId = Some(ImdbId("tt1")), tmdbId = Some(TmdbId(2)))

  private def enqueuer(queue: TaskQueue, country: Country = Country.default) =
    new RatingEnqueuer(queue, new InMemoryFreshnessStore, new DueWindow(4.hours), new RatingGiveUps, country)

  "RatingEnqueuer" should "enqueue Filmweb RIGHT AFTER IMDb — before RT/MC — under a per-tick cap" in {
    // Filmweb is a full enrichment peer of IMDb now (RatingSources order), so
    // when the reaper's cap can't fit all four eligible sources, Filmweb takes
    // the slot ahead of RT/MC. A fully-resolved row is eligible for all four;
    // cap the enqueue at 2 and only IMDb + Filmweb should land.
    val queue = new InMemoryTaskQueue

    thePoint {
      enqueuer(queue).enqueueDueFor(CacheKey("Film", None, titleNormalizer), row, now, limit = 2).added shouldBe 2

      queue.waitingCount(TaskType.ImdbRating)    shouldBe 1
      queue.waitingCount(TaskType.FilmwebRating) shouldBe 1
      queue.waitingCount(TaskType.RtRating)      shouldBe 0
      queue.waitingCount(TaskType.McRating)      shouldBe 0
    }
  }

  it should "enqueue all four eligible sources when the cap allows" in {
    val queue = new InMemoryTaskQueue
    thePoint {
      enqueuer(queue).enqueueDueFor(CacheKey("Film", None, titleNormalizer), row, now).added shouldBe 4
      Seq(TaskType.ImdbRating, TaskType.FilmwebRating, TaskType.RtRating, TaskType.McRating)
        .foreach(queue.waitingCount(_) shouldBe 1)
    }
  }

  private def stampEverySourceFresh(freshness: InMemoryFreshnessStore, key: CacheKey, row: MovieRecord): Unit =
    Seq(FreshnessKind.ImdbRating, FreshnessKind.FilmwebRating, FreshnessKind.RtRating, FreshnessKind.McRating)
      .foreach(k => freshness.markFresh(RatingTasks.dedupKey(k, key, row.tmdbId), k, now))

  it should "force-re-enqueue every source even when its freshness stamp is still fresh (a re-resolve stripped the scores)" in {
    val queue     = new InMemoryTaskQueue
    val freshness = new InMemoryFreshnessStore
    val enq       = new RatingEnqueuer(queue, freshness, new DueWindow(4.hours), new RatingGiveUps)
    val key       = CacheKey("Film", None, titleNormalizer)
    // Stamp all four sources fresh — the cadence now judges each "recently checked".
    thePoint {
      stampEverySourceFresh(freshness, key, row)

      // The normal, cadence-gated enqueue does nothing — every source reads fresh.
      enq.enqueueDueFor(key, row, now).added shouldBe 0
      // Forcing drops the stamps and re-enqueues all four regardless.
      enq.enqueueForcedFor(key, row, now).added shouldBe 4
      Seq(TaskType.ImdbRating, TaskType.FilmwebRating, TaskType.RtRating, TaskType.McRating)
        .foreach(queue.waitingCount(_) shouldBe 1)
    }
  }

  // A forced re-resolve strips the row and re-resolves TMDB synchronously, but the
  // imdbId is recovered ASYNCHRONOUSLY (`ImdbIdMissing` → `ImdbIdResolver`, which
  // landed ~1s later for the "Odyseja" re-enrich). So at force time the row is
  // IMDb-INELIGIBLE. Clearing the stamp only for eligible sources left IMDb on its
  // pre-strip stamp + backoff level — the reaper then judged it fresh for hours
  // while the row's imdbRating sat null. Forcing must reset the SCHEDULE for every
  // source, and let eligibility decide only what can be enqueued right now.
  it should "clear the freshness stamp of a not-yet-eligible source so it re-fetches as soon as its id lands" in {
    val queue     = new InMemoryTaskQueue
    val freshness = new InMemoryFreshnessStore
    val enq       = new RatingEnqueuer(queue, freshness, new DueWindow(4.hours), new RatingGiveUps)
    val key       = CacheKey("Film", None, titleNormalizer)
    // TMDB-resolved, but the imdbId hasn't been recovered yet.
    val row       = MovieRecord(tmdbId = Some(TmdbId(2)))
    thePoint {
      stampEverySourceFresh(freshness, key, row)

      // Only the three tmdbId-gated sources can be enqueued now — IMDb has no id yet.
      enq.enqueueForcedFor(key, row, now).added shouldBe 3
      queue.waitingCount(TaskType.ImdbRating) shouldBe 0

      // ...but IMDb's stamp is gone all the same, so the moment the id lands the
      // ordinary cadence-gated pass enqueues it instead of waiting out the backoff.
      freshness.lastFetchedAt(RatingTasks.dedupKey(FreshnessKind.ImdbRating, key, row.tmdbId)) shouldBe None
      enq.enqueueDueFor(key, row.copy(imdbId = Some(ImdbId("tt1"))), now).added shouldBe 1
      queue.waitingCount(TaskType.ImdbRating) shouldBe 1
    }
  }

  it should "NOT enqueue Filmweb in a non-Filmweb country (UK) — its handler is unwired there, so the task would re-release forever" in {
    val queue = new InMemoryTaskQueue
    // Fully resolved: eligible for all four sources, cap unbounded — yet UK drops Filmweb.
    thePoint {
      enqueuer(queue, Country.UnitedKingdom).enqueueDueFor(CacheKey("Film", None, titleNormalizer), row, now).added shouldBe 3
      queue.waitingCount(TaskType.FilmwebRating) shouldBe 0
      Seq(TaskType.ImdbRating, TaskType.RtRating, TaskType.McRating)
        .foreach(queue.waitingCount(_) shouldBe 1)
    }
  }

  // R3: a question the queue gave up on is asked again only when a fact in it changes. The drop left no freshness
  // stamp (the never-run census must still see the film), so the reaper found the key due on its next tick and asked
  // it afresh: two Akademia Polskiego Filmu event titles went through their 12 attempts about 500 times each.
  it should "leave a rating question the queue gave up on unasked until its title changes or a re-enrich forces it" in {
    val freshness = new InMemoryFreshnessStore
    val giveUps   = new RatingGiveUps
    val row       = MovieRecord(tmdbId = Some(TmdbId(2)))
    val asked     = CacheKey("Akademia Polskiego Filmu: Ostatni etap", None, titleNormalizer)
    def filmwebOnce(key: CacheKey, force: Boolean = false): Long = {
      val queue = new InMemoryTaskQueue
      val enqueuer = new RatingEnqueuer(queue, freshness, new DueWindow(4.hours), giveUps)
      if (force) enqueuer.enqueueForcedFor(key, row, now) else enqueuer.enqueueDueFor(key, row, now)
      queue.waitingCount(TaskType.FilmwebRating)
    }
    val dedupKey = RatingTasks.dedupKey(FreshnessKind.FilmwebRating, asked, row.tmdbId)
    filmwebOnce(asked) shouldBe 1

    giveUps.dropped(Task("t1", TaskType.FilmwebRating, dedupKey, RatingTasks.payload(asked), attempts = 12))

    thePoint {
      filmwebOnce(asked) shouldBe 0                                                         // the same question: not again
      filmwebOnce(CacheKey("Ostatni etap", None, titleNormalizer)) shouldBe 1              // a new title is a new question
      filmwebOnce(asked, force = true) shouldBe 1                                           // a re-enrich asks afresh
      filmwebOnce(asked) shouldBe 1                                                         // ...and the give-up is over
    }
  }

  it should "forget a give-up once its key is answered, and never remember a task that is no rating" in {
    val giveUps = new RatingGiveUps
    val payload = Map("title" -> "Film")
    giveUps.dropped(Task("t1", TaskType.FilmwebRating, "fw|tmdb:2", payload, attempts = 12))
    giveUps.snapshot shouldBe Map("fw|tmdb:2" -> payload)
    giveUps.answered(Task("t2", TaskType.FilmwebRating, "fw|tmdb:2", payload, attempts = 1))
    giveUps.snapshot shouldBe empty
    giveUps.dropped(Task("t3", TaskType.ScrapeChunk, "fw|tmdb:2", payload, attempts = 12))
    thePoint {
      giveUps.snapshot shouldBe empty
    }
  }
}
