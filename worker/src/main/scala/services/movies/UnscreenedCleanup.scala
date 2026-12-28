package services.movies

import tools.Spaces.trimmed
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.{ConcurrentHashMap, ScheduledExecutorService}

import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.{CacheKey, StoredMovieRecord}
import models.{MovieRecord, SourceData}
import play.api.Logging
import services.evidence.LatestTitleYear
import tools.Stoppable

/**
 * Drops rows that no cinema is currently showing — an empty (or husk-only) cinema
 * view. Without this cleanup the cache + Mongo grow forever, holding enrichment for
 * thousands of films that dropped out of all schedules months ago.
 *
 * EVENT-DRIVEN (2026-10-04; it was a daily walk of the whole cache). The cache hands
 * this class every film it holds as it changes ([[MovieCache.onResident]]) — the identity
 * projection's write, another writer's `putIfPresent`, a change-stream apply, a rehydrate's load —
 * and, on subscribing, every film it already holds. A film held with no live cinema slot
 * is nominated there and judged on this class's own thread moments later: the write that
 * leaves a film with no cinema is the event.
 *
 * What an event can miss, and the backstop each has:
 *  - nominations queued in memory when the process dies: the next boot's subscription
 *    hands over every film held, so each one still empty is nominated then;
 *  - another process's write whose change-stream event never arrived: the cache's own
 *    backstop rehydrate stores every row again, and each row it stores is nominated as
 *    any other write is. No periodic pass of this class's own is left.
 *
 * Trade-off: a film that returns after a gap pays the full re-enrichment
 * cost on its next scrape (TMDB search → IMDb suggestion → MC/RT/Filmweb
 * URL discovery + rating scrapes). Acceptable given how rarely a real
 * re-screening happens versus the steady-state churn of one-off events,
 * festival items, anniversary screenings, and similar.
 *
 * TWO WITNESSES, because that trade-off is only acceptable when the row is
 * genuinely dead. An empty in-memory `cinemaData` is not proof of that: a whole-cache
 * pass used to fire 20s after EVERY boot, and a cache that had not
 * finished hydrating read as "no cinema screens this film" for rows that are
 * playing tonight. On 2026-07-27 that cost 19 still-playing arthouse features
 * (`Filipinana (2026)`, `Clarissa (2026)`, `Błogosławieni niszczyciele (2026)`,
 * …) in a single pass 20s after a restart — and the delete cascade then cleared
 * the very `movie_slots` rows that disproved it, each logging `slots=3` on the
 * way out. The tell was that removals tracked BOOT COUNT, not the calendar:
 * 0 films dropped on each of 07-24/25/26 (1–3 boots), 32 on 07-27 (29 boots).
 *
 * So the in-memory view only NOMINATES a row; the REPOSITORY corroborates.
 * A row dies only when the durable store also reports no cinemas AND that read
 * actually succeeded — a FAILED read is not evidence of emptiness (it cannot
 * tell "no cinemas" from "Mongo did not answer"), which is why we take the
 * `*Checked` variant and not the bare `findById`. Both refusals are logged
 * via `RemovalAudit.cleanupSkipped` so a boot race that WOULD have deleted rows
 * stays visible even though nothing was removed.
 *
 * The witness is `MovieRepository.findByIdChecked` rather than `movie_slots`
 * directly, because mid-migration `movie_slots` is not the whole truth: a film
 * whose slots have not been rewritten since the split landed still carries its
 * cinemas in the `movies` document's embedded `sourceData`, and asking only the
 * slot store would convict it on the strength of a collection it was never
 * written to. `findByIdChecked` returns the row every other reader sees — the
 * UNION of `movie_slots` and the embedded map, per `SlotsRepository.merge` — and
 * reports a failed slot read as unreadable rather than as a film with no cinemas.
 * Exactly the rows a delete would clear, from exactly the read a serve would use.
 *
 * Lifecycle owned by the wiring (`start()` subscribes to the cache; `stop()` runs
 * at shutdown) — the class never self-subscribes or
 * self-schedules. The scheduler is injected so a spec can hold the work and run it.
 */
class UnscreenedCleanup(
  cache:      MovieCache,
  repository: MovieRepositoryReader,
  scheduler:  ScheduledExecutorService,
  // What each pass, and each write's nomination, reads the latest title year off: once, at its start.
  clock:      java.time.Clock
) extends Stoppable with Logging {

  // Keys a write nominated that no drain has judged yet, and whether a drain is queued for them.
  private val nominated   = ConcurrentHashMap.newKeySet[CacheKey]()
  private val drainQueued = new AtomicBoolean(false)

  /** Walk every cached row; drop the ones with no cinema slot left. Returns
   *  the count of rows removed. Public so a script (and tests) can invoke a
   *  one-shot pass.
   *
   *  An empty in-memory `cinemaData` only NOMINATES a row — it never convicts
   *  it. Every candidate is corroborated against the durable record, and a row
   *  dies only when THAT reports no cinemas either, on a read that actually
   *  succeeded. See the class doc for why. */
  def removeUnscreened(): Int = removeAmong(cache.entries)(using LatestTitleYear.of(clock))

  /** Judge the rows writes nominated since the last drain, as the cache holds them NOW: a row written
   *  again with a cinema since, or gone from the cache, is no candidate any more. */
  private[movies] def drainNominated(): Int = {
    drainQueued.set(false)
    val keys = nominated.asScala.toSeq
    keys.foreach(nominated.remove)
    removeAmong(keys.flatMap(key => cache.get(key).map(key -> _)))(using LatestTitleYear.of(clock))
  }

  /** Called on the writer's thread, under its locks: only queue the key. */
  private def nominate(key: CacheKey): Unit = {
    nominated.add(key)
    if drainQueued.compareAndSet(false, true) then
      scheduler.execute(quietly("cleanup of nominated rows")(drainNominated()))
  }

  private def quietly(what: String)(body: => Int): Runnable = () =>
    Try(body).failed.foreach(exception => logger.error(s"Unscreened-row $what failed: ${exception.getMessage}"))

  private def unscreened(record: MovieRecord)(using LatestTitleYear): Boolean = !record.cinemaData.values.exists(alive)

  private def removeAmong(rows: Seq[(CacheKey, MovieRecord)])(using LatestTitleYear): Int = {
    val checked = unscreenedKeys(rows).map(key => key -> repository.findByKeyChecked(key))
    val judged  = judge(checked)

    RemovalAudit.cleanupSkipped("unscreened-cleanup", judged.stillHeld.map(label), reason = "stored-record-still-holds-cinemas")
    RemovalAudit.cleanupSkipped("unscreened-cleanup", judged.unreadable.map(label), reason = "stored-record-read-failed")

    // Dropped only while the cache still holds it unscreened, under the title lock its writes take: a scrape
    // landing a slot since the checks above keeps it.
    val dropped = judged.orphans.filter(cache.invalidateIf(_)(unscreened))
    reportDropped(dropped, judged.orphans)
    dropped.size
  }

  private def unscreenedKeys(rows: Seq[(CacheKey, MovieRecord)])(using LatestTitleYear): Seq[CacheKey] =
    rows.collect { case (key, record) if unscreened(record) => key }

  /** What the durable store said of the candidates. An ABSENT row (`None`, read fine) is nothing to keep and nothing to
   *  lose: the cache holds a key the corpus doesn't, so dropping it is the whole point of this pass. */
  private def judge(checked: Seq[(CacheKey, tools.ReadOutcome[StoredMovieRecord])])(using LatestTitleYear): UnscreenedCleanup.Judged = {
    val (unreadable, read)  = checked.partition(_._2.isFailed)
    val (stillHeld, absent) = read.partition { case (_, row) => holdsCinemas(row.answered) }
    UnscreenedCleanup.Judged(stillHeld.map(_._1), unreadable.map(_._1), absent.map(_._1))
  }

  private def reportDropped(dropped: Seq[CacheKey], orphans: Seq[CacheKey]): Unit = {
    if dropped.nonEmpty then {
      logger.info(s"Unscreened-row cleanup: dropped ${dropped.size} row(s) with no current screenings.")
      RemovalAudit.filmsRemoved("unscreened-cleanup", dropped.map(label), reason = "no-current-screenings")
    }
    if dropped.size < orphans.size then
      logger.info(s"Unscreened-row cleanup: kept ${orphans.size - dropped.size} row(s) a write gave a cinema since, " +
        "or the store would not delete.")
  }

  /** Does the stored row still name a cinema? The same `cinemaData` view the cache
   *  nominated on, so the two witnesses answer the same question of different stores
   *  rather than two questions of one. */
  private def holdsCinemas(row: Option[StoredMovieRecord])(using LatestTitleYear): Boolean =
    row.exists(_.record.cinemaData.values.exists(alive))

  /** Is this cinema slot evidence that a cinema still HAS this film, or is it a husk?
   *
   *  "A cinema-keyed slot exists" was the old test, and it is too weak: a slot can
   *  survive its listing and keep the key while losing everything in it. Prod holds 146
   *  rows whose every cinema slot carries no title at all — the row's display title then
   *  falls back to its `_id` (`web_movies` really does serve one reading
   *  "Klapskinokobietjakzyczebyniezwariowac") — and not one of them was ever nominated,
   *  because the husk counted as a cinema. 92 of them still hold a tmdbId, so
   *  `EnrichmentReaper` keeps refreshing their ratings forever.
   *
   *  A TITLE is the evidence a cinema named the film. SHOWTIMES are the evidence one is
   *  showing it, and either alone is enough to keep the row: two of those 146 are
   *  genuinely playing tonight under a slot that carries showtimes but no title
   *  (`najswietszeserce|2025`), and convicting on the missing title alone would have
   *  deleted a live film — the very failure this class exists to prevent.
   *
   *  `showtimeStartMinutes` is why one predicate can serve BOTH witnesses. The cache-resident
   *  view has been through `ShowtimesDigest.stripForCache`, which empties `showtimes` and
   *  records the starts it replaced — so the nominating side can still tell a slot that
   *  HAD showtimes from one that never did, and asks the same question of its own store
   *  that the repository asks of the durable one. */
  private def alive(slot: SourceData): Boolean =
    slot.title.exists(_.trimmed.nonEmpty) || slot.showtimes.nonEmpty || slot.showtimeStartMinutes.exists(_.nonEmpty)

  private def label(key: CacheKey): String = s"${key.cleanTitle} (${key.year.fold("—")(_.toString)})"

  def start(): Unit = {
    cache.onResident((key, film) => film.foreach(f => if unscreened(f.record)(using LatestTitleYear.of(clock)) then nominate(key)))
    logger.info("Unscreened-row cleanup: on each film the cache holds with no cinema, the ones held at boot included.")
  }

  def stop(): Unit = scheduler.shutdown()
}

object UnscreenedCleanup {
  /** The candidates by what the durable store said: still holding cinemas (kept), unreadable (kept), absent (orphans). */
  private[movies] final case class Judged(stillHeld: Seq[CacheKey], unreadable: Seq[CacheKey], orphans: Seq[CacheKey])
}
