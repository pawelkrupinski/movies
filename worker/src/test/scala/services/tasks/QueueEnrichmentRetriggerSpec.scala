package services.tasks

import models.FreshnessKind
import models.{CacheKey, ImdbId, TmdbId}

import models.TaskType

import services.movies.SingleCountryNormalizer.titleNormalizer

import models.{Country, MovieRecord, Source, SourceData, Tmdb}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.freshness.InMemoryFreshnessStore
import services.movies.RetriggerKind

import scala.concurrent.duration._
import tools.ThePoint.thePoint

class QueueEnrichmentRetriggerSpec extends AnyFlatSpec with Matchers {

  private def fixtureFor(country: Country) = {
    val queue   = new InMemoryTaskQueue
    val fresh   = new InMemoryFreshnessStore
    val trigger = new QueueEnrichmentRetrigger(new RetriggerEnqueuer(queue, fresh),
      RatingSources.forCountry(country), titleNormalizer)
    (queue, fresh, trigger)
  }

  private def fixture = fixtureFor(Country.Poland)

  private def drain(queue: InMemoryTaskQueue): Seq[Task] =
    Iterator.continually(queue.claim(WorkerId("w"), 5.minutes, _root_.tools.SpecClock.Pinned.instant())).takeWhile(_.isDefined).flatten.toSeq

  private val filmKey    = CacheKey("Ojczyzna", Some(2026), titleNormalizer)
  private val resolved = MovieRecord(tmdbId = Some(TmdbId(1437696)), imdbId = Some(ImdbId("tt37304295")),
    data = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Fatherland"))))

  "QueueEnrichmentRetrigger" should "enqueue exactly the tasks for the given kinds — one per case" in {
    val (queue, _, trigger) = fixture
    trigger.retrigger(filmKey, resolved, Set(RetriggerKind.ImdbRating, RetriggerKind.FilmwebRating), _root_.tools.SpecClock.Pinned.instant())
    thePoint {
      drain(queue).map(_.taskType).toSet shouldBe Set(TaskType.ImdbRating, TaskType.FilmwebRating)
    }
  }

  it should "DROP a FilmwebRating retrigger in a non-Filmweb country (UK) — no handler-less task" in {
    // The merge decision (common) is country-blind and emits FilmwebRating for any
    // resolved row; the UK worker wires no Filmweb handler, so enqueuing it would
    // hot-loop forever in `waiting` ("no handler for FilmwebRating"). The country
    // gate must drop it while still enqueuing the sources UK DOES wire.
    val (queue, _, trigger) = fixtureFor(Country.UnitedKingdom)
    trigger.retrigger(filmKey, resolved,
      Set(RetriggerKind.ImdbRating, RetriggerKind.FilmwebRating, RetriggerKind.RtRating, RetriggerKind.McRating), _root_.tools.SpecClock.Pinned.instant())
    thePoint {
      drain(queue).map(_.taskType).toSet shouldBe
        Set(TaskType.ImdbRating, TaskType.RtRating, TaskType.McRating) // FilmwebRating dropped
    }
  }

  it should "KEEP a FilmwebRating retrigger in a Filmweb country (Poland)" in {
    val (queue, _, trigger) = fixtureFor(Country.Poland)
    trigger.retrigger(filmKey, resolved, Set(RetriggerKind.FilmwebRating), _root_.tools.SpecClock.Pinned.instant())
    thePoint {
      drain(queue).map(_.taskType) shouldBe Seq(TaskType.FilmwebRating)
    }
  }

  it should "INVALIDATE the tmdbId-keyed freshness stamp so the re-fetch isn't deduped away" in {
    val (queue, fresh, trigger) = fixture
    val dedup = RatingTasks.dedupKey(FreshnessKind.ImdbRating, filmKey, resolved.tmdbId)
    fresh.markFresh(dedup, FreshnessKind.ImdbRating, java.time.Instant.parse("2026-06-01T10:00:00Z"))
    fresh.lastFetchedAt(dedup) should not be empty            // fresh before

    trigger.retrigger(filmKey, resolved, Set(RetriggerKind.ImdbRating), _root_.tools.SpecClock.Pinned.instant())

    thePoint {
      fresh.lastFetchedAt(dedup) shouldBe empty                 // cleared, so the handler re-gate runs it
      drain(queue).map(_.dedupKey) should contain (dedup)       // enqueued under the same filmKey
    }
  }

  it should "enqueue a ResolveImdbId task with a search title" in {
    val (queue, _, trigger) = fixture
    trigger.retrigger(filmKey, resolved.copy(searchTitle = Some("Fatherland")), Set(RetriggerKind.ResolveImdbId), _root_.tools.SpecClock.Pinned.instant())
    val tasks = drain(queue)
    thePoint {
      tasks should have size 1
      tasks.head.taskType shouldBe TaskType.ResolveImdbId
      EnrichTaskKeys.searchTitleOf(tasks.head.payload) shouldBe Some("Fatherland")
    }
  }

  "RetriggerEnqueuer.jobOf" should "clear a rating's own dedup stamp, and none for the IMDb-id resolve, the one job reading the search title" in {
    val rating = RetriggerEnqueuer.jobOf(RetriggerTask.Rating(TaskType.ImdbRating, FreshnessKind.ImdbRating), filmKey, resolved.tmdbId,
      fail("a rating job read the search title"))
    (rating.dedup, rating.staleStamp) shouldBe
      ((RatingTasks.dedupKey(FreshnessKind.ImdbRating, filmKey, resolved.tmdbId), Some(RatingTasks.dedupKey(FreshnessKind.ImdbRating, filmKey, resolved.tmdbId))))
    val resolve = RetriggerEnqueuer.jobOf(RetriggerTask.ResolveImdbId, filmKey, resolved.tmdbId, "Fatherland")
    thePoint {
      (resolve.taskType, resolve.staleStamp, EnrichTaskKeys.searchTitleOf(resolve.payload)) shouldBe
        ((TaskType.ResolveImdbId, None, Some("Fatherland")))
    }
  }

  "QueueEnrichmentRetrigger.notes" should "say what was dropped, then what was enqueued, and nothing for an empty side" in {
    thePoint {
      QueueEnrichmentRetrigger.notes(filmKey, Set(RetriggerKind.ImdbRating), Set(RetriggerKind.FilmwebRating)) shouldBe Seq(
        "Dropping FilmwebRating retrigger for 'Ojczyzna' — source not enabled in this country",
        "Merge retrigger for 'Ojczyzna' (2026): ImdbRating")
      QueueEnrichmentRetrigger.notes(filmKey, Set.empty, Set.empty) shouldBe Nil
    }
  }
}
