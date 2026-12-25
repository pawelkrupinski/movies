package services.tasks

import models.FreshnessKind
import models.{CacheKey, TmdbId}

import models.TaskType

import services.movies.SingleCountryNormalizer.titleNormalizer

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.attempts.InMemoryEnrichmentAttemptStore
import models.AttemptOutcome
import services.freshness.InMemoryFreshnessStore

import java.time.{Clock, Instant, ZoneOffset}
import scala.collection.mutable
import scala.concurrent.duration._

class RatingTasksSpec extends AnyFlatSpec with Matchers {

  // ── RatingWork ─────────────────────────────────────────────────────────

  private val dueWindow = new DueWindow(4.hours)

  // The cadence specs refresh once, then again seven hours on — both on fixed clocks.
  private val Earlier = Instant.parse("2026-06-01T10:00:00Z")
  private val earlier = Clock.fixed(Earlier, ZoneOffset.UTC)
  private def cadence    = new services.cadence.InMemoryRatingCadenceStore

  private def ratingTask(dedup: String, title: String, year: Option[Int]) =
    Task("id", TaskType.ImdbRating, dedup,
      Map(RatingTasks.TitleKey -> title, RatingTasks.YearKey -> year.map(_.toString).getOrElse("")), attempts = 1)

  "RatingWork" should "refresh and mark fresh when stale" in {
    var calls: List[(String, Option[Int])] = Nil
    val fresh = new InMemoryFreshnessStore
    val h     = new RatingWork(TaskType.ImdbRating, FreshnessKind.ImdbRating, fresh, dueWindow, cadence, (t, y) => { calls ::= (t, y); Some("7.5") }, earlier, attempts = _root_.services.attempts.EnrichmentAttemptStore.NoOp)
    h.handle(ratingTask("imdb|dune|2024", "dune", Some(2024))) shouldBe HandlerOutcome.Done
    calls shouldBe List(("dune", Some(2024)))
    fresh.isFresh("imdb|dune|2024", FreshnessKind.ImdbRating, Earlier) shouldBe true
  }

  it should "skip without refreshing when already fresh" in {
    var calls = 0
    val fresh = new InMemoryFreshnessStore
    fresh.markFresh("imdb|dune|", FreshnessKind.ImdbRating, Earlier)
    val h = new RatingWork(TaskType.ImdbRating, FreshnessKind.ImdbRating, fresh, dueWindow, cadence, (_, _) => { calls += 1; Some("7.5") }, earlier, attempts = _root_.services.attempts.EnrichmentAttemptStore.NoOp)
    h.handle(ratingTask("imdb|dune|", "dune", None)) shouldBe HandlerOutcome.Skipped
    calls shouldBe 0
  }

  /** Film 7's IMDb rating refreshed at `clock`, the refresh reporting `shown` as the value it displays now. */
  private def refreshReporting(shown: Option[String], cadence: services.cadence.InMemoryRatingCadenceStore, fresh: InMemoryFreshnessStore, clock: Clock): Unit = {
    new RatingWork(TaskType.ImdbRating, FreshnessKind.ImdbRating, fresh, new DueWindow(1.hour), cadence, (_, _) => shown, clock, attempts = _root_.services.attempts.EnrichmentAttemptStore.NoOp)
      .handle(ratingTask("imdb|tmdb:7", "X", None)) shouldBe HandlerOutcome.Done
    ()
  }

  it should "record the displayed-value change into the cadence: no-change grows the streak, a change resets it" in {
    val cad   = new services.cadence.InMemoryRatingCadenceStore
    val fresh = new InMemoryFreshnessStore
    // First refresh reports NO visible change → streak grows to 1.
    refreshReporting(None, cad, fresh, earlier)
    cad.statsFor("imdb|tmdb:7").map(_.unchangedStreak) shouldBe Some(1)

    // A later refresh that DOES move the value snaps the streak back to 0 and
    // records the new displayed value as the last change.
    refreshReporting(Some("7.2"), cad, fresh, Clock.fixed(Earlier.plusSeconds(7.hours.toSeconds), ZoneOffset.UTC))
    cad.statsFor("imdb|tmdb:7").map(_.unchangedStreak)        shouldBe Some(0)
    cad.statsFor("imdb|tmdb:7").flatMap(_.lastChange).map(_.to) shouldBe Some("7.2")
  }

  it should "not log a phantom change when a re-keyed row re-reports the same displayed value" in {
    // Reproduces the "Basia" flap: a title-rule fold re-keys the cache row, so the
    // per-row refresh re-resolves None → 7.3 and re-reports the SAME 7.3 twice. The
    // tmdbId-keyed cadence must see one change, then a no-change (streak grows) —
    // not two changes that pin the film to the base interval.
    val cad   = new services.cadence.InMemoryRatingCadenceStore
    val fresh = new InMemoryFreshnessStore
    refreshReporting(Some("7.3"), cad, fresh, earlier)
    cad.statsFor("imdb|tmdb:7").map(_.windowChanges) shouldBe Some(1)

    refreshReporting(Some("7.3"), cad, fresh, Clock.fixed(Earlier.plusSeconds(7.hours.toSeconds), ZoneOffset.UTC))
    cad.statsFor("imdb|tmdb:7").map(_.windowChanges)   shouldBe Some(1)  // still one change, no phantom
    cad.statsFor("imdb|tmdb:7").map(_.unchangedStreak) shouldBe Some(1)  // backed off instead
    cad.statsFor("imdb|tmdb:7").flatMap(_.prevChange)  shouldBe None
  }

  // The /debug per-film expand section answers "did this source's last attempt
  // actually work". Until it was recorded, a fetch that ERRORED and a fetch that
  // ran fine but reported no change were indistinguishable — both arrived here as
  // `None`, both stamped freshness, both fed the cadence a no-change (backing the
  // source off toward the 4-day cap). See models.AttemptOutcome.
  it should "record a changed attempt under the task's dedup key" in {
    val attempts = new InMemoryEnrichmentAttemptStore
    new RatingWork(TaskType.ImdbRating, FreshnessKind.ImdbRating, new InMemoryFreshnessStore, dueWindow,
                      cadence, (_, _) => Some("8.3"), earlier, attempts = attempts)
      .handle(ratingTask("imdb|tmdb:7", "X", None)) shouldBe HandlerOutcome.Done
    attempts.all().toMap.get("imdb|tmdb:7").map(_.outcome) shouldBe Some(AttemptOutcome.Changed("8.3"))
  }

  it should "record an unchanged attempt distinctly from a failed one" in {
    val attempts = new InMemoryEnrichmentAttemptStore
    new RatingWork(TaskType.ImdbRating, FreshnessKind.ImdbRating, new InMemoryFreshnessStore, dueWindow,
                      cadence, (_, _) => None, earlier, attempts = attempts)
      .handle(ratingTask("imdb|tmdb:7", "X", None)) shouldBe HandlerOutcome.Done
    attempts.all().toMap.get("imdb|tmdb:7").map(_.outcome) shouldBe Some(AttemptOutcome.Unchanged)
  }

  it should "record a throwing refresh as Failed, carrying the error, and still propagate the exception" in {
    val attempts = new InMemoryEnrichmentAttemptStore
    val handler  = new RatingWork(TaskType.ImdbRating, FreshnessKind.ImdbRating, new InMemoryFreshnessStore,
                                     dueWindow, cadence,
                                     (_, _) => throw new RuntimeException("HTTP 503 from imdb.com"),
                                     earlier, attempts = attempts)

    // Recording must not swallow: the queue's retry/backoff still sees the failure.
    a[RuntimeException] should be thrownBy handler.handle(ratingTask("imdb|tmdb:7", "X", None))

    attempts.all().toMap.get("imdb|tmdb:7").map(_.outcome) shouldBe
      Some(AttemptOutcome.Failed("RuntimeException: HTTP 503 from imdb.com"))
  }

  it should "not touch the cadence for a task it skips as still-fresh" in {
    val cad   = new services.cadence.InMemoryRatingCadenceStore
    val fresh = new InMemoryFreshnessStore
    fresh.markFresh("imdb|tmdb:7", FreshnessKind.ImdbRating, Earlier)
    new RatingWork(TaskType.ImdbRating, FreshnessKind.ImdbRating, fresh, dueWindow, cad, (_, _) => Some("7.5"), earlier, attempts = _root_.services.attempts.EnrichmentAttemptStore.NoOp)
      .handle(ratingTask("imdb|tmdb:7", "X", None)) shouldBe HandlerOutcome.Skipped
    cad.statsFor("imdb|tmdb:7") shouldBe None
  }

  it should "act on (not skip) a task the reaper deems due even when it is still inside the rolling TTL" in {
    // Regression: the reaper enqueues on a phase-window boundary; the handler used
    // to re-gate on a rolling 4h TTL. A row refreshed just before its boundary is
    // due again just after it, yet still within the TTL — so the handler skipped a
    // task the reaper kept enqueuing every tick, churning the queue without ever
    // refreshing it. Both now share DueWindow, so a due task is always acted on.
    val period = 4.hours.toMillis
    val dedup  = "imdb|dune|2024"
    val phase  = tools.DueBoundary.hashedPhaseMillis(dedup, period)
    val w      = 100L
    val stampedAt = Instant.ofEpochMilli(phase + w * period + period - 60000)       // 1 min before the boundary (window w)
    val now       = Instant.ofEpochMilli(phase + (w + 1) * period + 60000)          // 1 min after  the boundary (window w+1)
    // Elapsed is only ~2 min, so the old rolling-TTL re-gate (4h) would skip it.
    var calls = 0
    val fresh = new InMemoryFreshnessStore
    fresh.markFresh(dedup, FreshnessKind.ImdbRating, stampedAt)
    val h = new RatingWork(TaskType.ImdbRating, FreshnessKind.ImdbRating, fresh, dueWindow, cadence,
      (_, _) => { calls += 1; Some("7.5") }, Clock.fixed(now, ZoneOffset.UTC), attempts = _root_.services.attempts.EnrichmentAttemptStore.NoOp)
    h.handle(ratingTask(dedup, "dune", Some(2024))) shouldBe HandlerOutcome.Done
    calls shouldBe 1
  }

  // ── first-rating-attempt delay metric ─────────────────────────────────────

  private def recordingMetrics(): (RatingLatencyMetrics, mutable.ListBuffer[(String, Double)]) = {
    val seen = mutable.ListBuffer.empty[(String, Double)]
    (new RatingLatencyMetrics { def recordFirstRatingDelay(site: String, seconds: Double): Unit = seen += ((site, seconds)) }, seen)
  }

  "RatingWork" should "record the TMDB-resolved → first-attempt delay per site, once (not on a later attempt)" in {
    val resolvedAt = Instant.parse("2026-06-21T10:00:00Z")
    val firstAt    = resolvedAt.plusSeconds(300) // a representative post-resolution delay
    val fresh      = new InMemoryFreshnessStore
    fresh.markFresh(RatingTasks.tmdbResolvedAtKey(TmdbId(1454157)), FreshnessKind.TmdbResolve, resolvedAt)

    val (metrics, seen) = recordingMetrics()
    val dedup = RatingTasks.dedupKey(FreshnessKind.ImdbRating, CacheKey("Kumotry", Some(2026), titleNormalizer), Some(TmdbId(1454157))) // imdb|tmdb:1454157
    val h = new RatingWork(TaskType.ImdbRating, FreshnessKind.ImdbRating, fresh, dueWindow, cadence,
      (_, _) => Some("7.5"), Clock.fixed(firstAt, ZoneOffset.UTC), metrics = metrics, attempts = _root_.services.attempts.EnrichmentAttemptStore.NoOp)

    h.handle(ratingTask(dedup, "Kumotry", Some(2026))) shouldBe HandlerOutcome.Done
    seen.toList shouldBe List(("imdb", 300.0))

    // Same tick → now fresh, so a second pickup is skipped and records nothing more.
    h.handle(ratingTask(dedup, "Kumotry", Some(2026))) shouldBe HandlerOutcome.Skipped
    seen.toList shouldBe List(("imdb", 300.0))
  }

  it should "not record a delay for a legacy title-keyed rating (no tmdbId to correlate)" in {
    val fresh = new InMemoryFreshnessStore
    fresh.markFresh(RatingTasks.tmdbResolvedAtKey(TmdbId(1454157)), FreshnessKind.TmdbResolve, Instant.parse("2026-06-21T10:00:00Z"))
    val (metrics, seen) = recordingMetrics()
    val h = new RatingWork(TaskType.ImdbRating, FreshnessKind.ImdbRating, fresh, dueWindow, cadence, (_, _) => Some("7.5"), earlier, metrics = metrics, attempts = _root_.services.attempts.EnrichmentAttemptStore.NoOp)

    h.handle(ratingTask("imdb|kumotry|2026", "Kumotry", Some(2026))) shouldBe HandlerOutcome.Done
    seen shouldBe empty
  }

  "RatingTasks.outcomeOf" should "name a value set, nothing set, and a failure" in {
    RatingTasks.outcomeOf(scala.util.Success(Some("7.5"))) shouldBe AttemptOutcome.Changed("7.5")
    RatingTasks.outcomeOf(scala.util.Success(None)) shouldBe AttemptOutcome.Unchanged
    RatingTasks.outcomeOf(scala.util.Failure(new IllegalStateException("down"))) shouldBe AttemptOutcome.Failed("IllegalStateException: down")
  }

  "RatingTasks.searchTitleOf" should "prefer the row's searchTitle, then its original title, then the api-query form of the clean title" in {
    val key = CacheKey("Kino bez barier: Freak Show (AD)", Some(2026), titleNormalizer)
    val original = Map[models.Source, models.SourceData](models.Tmdb -> models.SourceData(originalTitle = Some("O")))
    RatingTasks.searchTitleOf(key, models.MovieRecord(searchTitle = Some("S"), data = original), titleNormalizer) shouldBe "S"
    RatingTasks.searchTitleOf(key, models.MovieRecord(data = original), titleNormalizer) shouldBe "O"
    RatingTasks.searchTitleOf(key, models.MovieRecord(), titleNormalizer) shouldBe titleNormalizer.searchQuery(key.cleanTitle)
  }
}
