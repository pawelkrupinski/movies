package services.tasks

import java.time.Instant

import models.CacheKey
import models.{Country, MovieRecord}
import services.evidence.LatestTitleYear
import services.freshness.FreshnessStore
import models.Enqueued

/**
 * Enqueues the due rating-refresh tasks for a SINGLE resolved row. Shared by the
 * two callers that need that decision so they can't drift:
 *
 *   - [[EnrichmentReaper]]'s per-tick corpus walk (capped + phase-spread); and
 *   - the newcomer-fold path (`MovieService.announceResolvedNewMovie`), which kicks
 *     a freshly-promoted film's ratings the instant it resolves rather than waiting
 *     for the reaper's next tick. That's a trickle (a handful of promotions a day),
 *     not the corpus-wide cohort the old `TmdbResolved` fan-out was — so it doesn't
 *     reintroduce the enqueue burst the reaper's cap exists to smooth.
 *
 * Centralises the per-row decision: which sources the row is eligible for (IMDb
 * needs an imdbId; the others a resolved tmdbId), the tmdbId-keyed dedup key with
 * the legacy title-key fallback, the [[DueWindow]] gate, and the queue's own dedup.
 */
class RatingEnqueuer(
  queue:     TaskProducer,
  freshness: FreshnessStore,
  // The shared due schedule. The SAME instance must back the [[RatingWork]] so
  // this enqueue gate and that execution gate agree on what counts as due — see
  // [[DueWindow]].
  dueWindow: DueWindow,
  // The questions the queue gave up on, which stay unasked until a fact in them changes (R3) — the SAME instance
  // the task settlement records drops into.
  giveUps: RatingGiveUps,
  // The country this enqueuer serves — selects which rating sources apply. Defaults
  // to Poland so tests and single-country paths keep the historical (Filmweb-on)
  // behaviour; the worker wiring passes the actual per-country value so a non-Filmweb
  // country (UK) never enqueues a handler-less FilmwebRating task (see RatingSources).
  country: Country = Country.default
) {
  // The eligibility rule lives in RatingSources so the metrics census can't drift
  // from what this actually enqueues (see RatingSources). `forCountry` also drops
  // sources this country doesn't wire a handler for (Filmweb outside Poland).
  private val sources = RatingSources.forCountry(country)

  /** How many rating sources exist (for the reaper's start-up log). */
  val sourceCount: Int = sources.size

  /** Enqueue up to `limit` of `record`'s eligible, now-due rating sources, returning
   *  how many were NEWLY added (a not-due or already-queued source doesn't count) and how
   *  many enqueues the queue could not answer.
   *  `limit` lets the reaper honour its per-tick cap across rows; the newcomer path
   *  leaves it unbounded — one row enqueues at most the four sources.
   *
   *  [[enqueueForcedFor]] re-fetches every source regardless of the adaptive cadence: it drops
   *  EVERY source's freshness stamps first — including those the row isn't eligible
   *  for yet — so a stamp that would otherwise read "recently checked" no longer
   *  gates the enqueue. A (re)resolve uses this — `resetToScrapedData` strips the
   *  row's scores, but the stamps survive, so without forcing the reaper judges each
   *  source fresh and never re-fetches, leaving the film rating-less. Clearing even
   *  the ineligible sources puts the row in the same schedule state as a film
   *  resolving for the FIRST time (no stamps at all), which is the whole intent of a
   *  forced re-enrich. */
  def enqueueDueFor(key: CacheKey, record: MovieRecord, now: Instant, limit: Int = Int.MaxValue): Enqueued =
    enqueueDue(questionsFor(key, record), key, record, now, limit)

  /** [[enqueueDueFor]] after clearing EVERY source's stamps: the forced re-fetch described above. */
  def enqueueForcedFor(key: CacheKey, record: MovieRecord, now: Instant, limit: Int = Int.MaxValue): Enqueued = {
    val questions = questionsFor(key, record)
    questions.foreach(clearSchedule)
    enqueueDue(questions, key, record, now, limit)
  }

  private def questionsFor(key: CacheKey, record: MovieRecord): Seq[RatingEnqueuer.Question] =
    sources.map(s => RatingEnqueuer.Question(s, RatingTasks.dedupKey(s.kind, key, record.tmdbId), RatingTasks.dedupKey(s.kind, key)))

  private def enqueueDue(questions: Seq[RatingEnqueuer.Question], key: CacheKey, record: MovieRecord, now: Instant, limit: Int): Enqueued = {
    given LatestTitleYear = LatestTitleYear.at(now) // the caller's one read of the time (CLAUDE.md, "Read once")
    val payload = RatingTasks.payload(key)
    val due     = RatingEnqueuer.due(questions.filter(_.source.eligible(record)).map(q => q -> lastFetched(q)), payload,
      giveUps.snapshot, dueWindow, now)
    Enqueued.upTo(limit, due.iterator)((q, _) => queue.enqueued(q.source.taskType, q.dedupKey, payload, submittedAt = now))
  }

  // A forced refresh clears both stamps so the source reads as never-fetched
  // and re-fetches now (the re-resolve strip healer). Done for EVERY source,
  // not just the currently-eligible ones: a forced re-resolve strips the row
  // and recovers its imdbId ASYNCHRONOUSLY (`ImdbIdMissing` → `ImdbIdResolver`),
  // so IMDb is still ineligible here and would otherwise keep its pre-strip
  // stamp — leaving the reaper to judge it fresh for hours while the stripped
  // `imdbRating` sat null. Clearing the schedule is what "forced" means;
  // eligibility decides only what can be enqueued *now*, and a source
  // whose id lands a moment later is picked up by the very next reaper tick.
  // A re-enrich also ends any give-up on the question.
  private def clearSchedule(question: RatingEnqueuer.Question): Unit = {
    freshness.invalidate(question.dedupKey)
    freshness.invalidate(question.legacyKey)
    giveUps.forget(question.dedupKey)
  }

  // Honour a stamp left under the legacy title-based key so switching to
  // tmdbId-keyed freshness doesn't re-queue a row that's fresh under its old
  // key. (Drop the fallback once no legacy stamps remain — see EnrichmentReaper.)
  private def lastFetched(question: RatingEnqueuer.Question): Option[Instant] =
    freshness.lastFetchedAt(question.dedupKey).orElse(freshness.lastFetchedAt(question.legacyKey))
}

object RatingEnqueuer {
  /** One source's rating question about a row: its tmdbId-keyed dedup key and the legacy title-keyed one. */
  final case class Question(source: RatingSources.RatingSource, dedupKey: String, legacyKey: String)

  /** Of the eligible `asked` questions (each with when it last ran), those due on `dueWindow` at `now` and not given
   *  up on with this very `payload` (`givenUp`: the give-ups' dedup key -> payload), in source order. */
  def due(asked: Seq[(Question, Option[Instant])], payload: Map[String, String], givenUp: Map[String, Map[String, String]],
          dueWindow: DueWindow, now: Instant): Seq[Question] =
    asked.collect { case (q, last) if dueWindow.isDue(q.dedupKey, last, now) && !givenUp.get(q.dedupKey).contains(payload) => q }
}
