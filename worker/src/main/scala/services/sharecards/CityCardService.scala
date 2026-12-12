package services.sharecards

import java.time.{Clock, Instant}

import scala.concurrent.duration.*

import models.{City, CitySlug}
import services.tasks.{DueWindow, TaskProducer}
import models.Enqueued
import models.TaskType

/**
 * The country's CITY share cards: one per city in the catalog, `city-<slug>.jpg` in the share-card
 * directory beside the film cards, served by Caddy at `/share-cards/<cc>/city-<slug>.jpg` and named
 * by every `/{city}/` page's `og:image` (the web's `ShareCardUrl.city`).
 *
 * WHAT A CARD DRAWS (`tools.CityCardRenderer`, drawn and written by [[CityCardWriter]]): the posters of the films the city shows most widely —
 * ranked by how many of its cinemas show each, read off `web_screenings` — under the brand, the
 * city's localised heading and the rating pills. The posters come from the film cards' own poster
 * cache, so a city card fetches nothing: a film whose poster is not cached is skipped.
 *
 * WHEN, spread like the scrapes. Every city is re-rendered once a [[Period]] (a week), each at its
 * own phase hashed from its key ([[DueWindow]], the schedule the scrape and rating reapers share),
 * so the fleet's ~3,000 cities trickle through the week instead of arriving at once. A reaper tick
 * ([[enqueueDue]], every minute, claimed) enqueues the cities with NO card first — a new city, a
 * lost directory — then the ones whose phase came round, at most [[MaxEnqueuePerTick]] a tick; the
 * handler re-checks the same schedule at pickup. A card's "last rendered" is its file's mtime, so
 * the schedule needs no storage and survives restarts. A re-render that would draw the same picture
 * only moves the mtime (`unchanged`).
 *
 * A render that FAILS or is REFUSED moves no mtime, so the schedule alone would ask for that city
 * again at every tick, decoding its posters each time. [[CityCardBackoff]] holds such a city out of
 * the reaper's ticks for a wait that doubles while it keeps failing; a drawn card clears it. And a
 * city with no card is refused before anything is read or decoded when the directory has no room.
 *
 * Cards of cities gone from the catalog are pruned by [[ShareCardJanitor]].
 */
class CityCardService(
  cities:  Seq[City],
  store:   ShareCardStore,
  writer:  CityCardWriter,
  queue:   TaskProducer,
  metrics: ShareCardMetrics,
  clock:   Clock,
  schedule: DueWindow = new DueWindow(CityCardService.Period),
  maxEnqueuePerTick: Int = CityCardService.MaxEnqueuePerTick
) {
  import CityCardService.*
  import ShareCardMetrics.CityOutcome

  private val citiesBySlug: Map[CitySlug, City] = cities.iterator.map(city => city.slug -> city).toMap

  private val backoff = new CityCardBackoff()

  /** The reaper's tick: enqueue the cities with no card, then those due, up to the cap; publish
   *  the coverage gauge. Returns what its enqueues came to: how many renders it added, and how many failed. */
  def enqueueDue(): Enqueued = {
    val now     = clock.instant()
    val written = cities.map(city => city -> store.written(store.cityCardPath(city)))
    coverage(written, now).foreach(metrics.cityCoverage)
    val ready   = written.filterNot { case (city, _) => backoff.holds(city.slug, now) }
    chosen(ready, schedule, now, maxEnqueuePerTick).foldLeft(Enqueued.Zero) { (sum, city) =>
      sum + queue.enqueued(TaskType.RenderCityCard, dedupKey(city), Map(CityKey -> city.slug.value), submittedAt = now)
    }
  }

  /** The handler's entry: render the city's card unless the schedule says it is not due — the
   *  same question [[enqueueDue]] asked, so the two never disagree. */
  def renderIfDue(slug: CitySlug): Option[String] =
    citiesBySlug.get(slug).flatMap { city =>
      val now     = clock.instant()
      val written = store.written(store.cityCardPath(city))
      Option.when(schedule.isDue(dedupKey(city), written, now))(renderAt(city, now))
    }

  /** Draw the city's card and write it ([[CityCardWriter]]), holding a city whose render failed or was refused out
   *  of the reaper's ticks for a while ([[CityCardBackoff]]); a drawn card clears that. */
  def render(city: City): String = renderAt(city, clock.instant())

  /** [[render]] at `now`, the instant its unit of work began: the card is stamped and a miss held from it. */
  private def renderAt(city: City, now: Instant): String = {
    val outcome = writer.render(city, now)
    outcome match {
      case CityOutcome.Rendered | CityOutcome.Unchanged => backoff.drawn(city.slug)
      case _                                            => backoff.missed(city.slug, now)
    }
    outcome
  }
}

object CityCardService {
  /** How often each city's card is re-rendered — once a week, spread like the scrapes':
   *  spread: the films a city shows turn over about weekly. */
  val Period: FiniteDuration = 7.days

  /** A card not rendered for this long counts as missing in the coverage gauge: one missed week. */
  val StaleAfter: FiniteDuration = 14.days

  /** The most renders one tick enqueues. Steady state is ~0.3 a minute (the US's ~2,000 cities over
   *  a week's 10,080 minutes); this bounds a cold start — a first deploy, a lost directory — at 20 a
   *  minute, the US's whole catalog in under two hours. Re-asking a city still waiting is a
   *  duplicate, so the queue never holds more than about this many. */
  val MaxEnqueuePerTick: Int = 20

  /** The first wait before the reaper asks again for a city whose render failed or was refused,
   *  doubled per further miss up to [[MaxFailureRetry]] — the renders are weekly, so a city held a
   *  few hours loses nothing a minute's retry would win. */
  val FirstFailureRetry: FiniteDuration = 10.minutes
  val MaxFailureRetry: FiniteDuration   = 6.hours

  val CityKey = "city"

  /** The share of cities whose card was written within [[StaleAfter]] of `now`; none to report without cities. */
  def coverage(written: Seq[(City, Option[Instant])], now: Instant): Option[Double] =
    Option.when(written.nonEmpty)(
      written.count { case (_, at) => at.exists(_.isAfter(now.minusMillis(StaleAfter.toMillis))) }.toDouble / written.size)

  /** The cities a tick enqueues: those with no card first, then those whose phase came round, at most `cap`. */
  def chosen(ready: Seq[(City, Option[Instant])], schedule: DueWindow, now: Instant, cap: Int): Seq[City] = {
    val missing = ready.collect { case (city, None) => city }
    val due     = ready.collect { case (city, at @ Some(_)) if schedule.isDue(dedupKey(city), at, now) => city }
    (missing ++ due).take(cap)
  }

  def dedupKey(city: City): String = s"city-card|${city.slug}"
}
