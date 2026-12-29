package services.sharecards

import io.prometheus.metrics.core.metrics.{Counter, Gauge}
import io.prometheus.metrics.model.registry.PrometheusRegistry

/**
 * The share-card pipeline's `/metrics` series, registered ONCE on the shared worker registry with
 * a leading `country` label; each country's wiring holds a [[ShareCardMetrics]] bound to its code.
 *
 * DIRECTORY GAUGES ARE READ FROM THE DIRECTORY, so every replica of a country publishes the same
 * numbers for the same directory: aggregate them with `max by (country, …)`, never `sum` (which
 * would count one directory once per replica). The counters are per process: `sum` them.
 *
 *  - `kinowo_worker_share_cards_bytes{kind}` / `_files{kind}` — everything on disk: film cards, the
 *    poster cache, the card bases and the city cards (`kind="card"|"poster"|"base"|"city"`), temp
 *    files included. One budget covers the sum.
 *  - `kinowo_worker_share_cards_volume_free_bytes` / `_volume_size_bytes` — the volume holding the
 *    directory; `_min_free_bytes` — the floor below which no new file is written
 *    (`KINOWO_SHARE_CARD_MIN_FREE_MB`, see [[ShareCardRoom]]).
 *  - `kinowo_worker_share_cards_refused_total{kind}` — new files the cap refused.
 *  - `kinowo_worker_share_cards_city_coverage_ratio` — the country's cities whose card was rendered
 *    within two weeks, over its cities ([[CityCardService]]).
 *  - `kinowo_worker_share_cards_city_render_total{outcome}` — city card renders by result.
 *  - `kinowo_worker_share_cards_current_bytes{kind}` — the part no pruner may delete: the cards
 *    `web_movies` points at and the posters of films on screen.
 *  - `kinowo_worker_share_cards_budget_bytes` — `KINOWO_SHARE_CARD_BUDGET_MB`.
 *  - `kinowo_worker_share_cards_coverage_ratio` — films on screen whose card for their current
 *    inputs exists, over films on screen (absent when none is). What says a backfill is done.
 *  - `kinowo_worker_share_cards_render_total{outcome,reason}` — renders by result and by why.
 *  - `kinowo_worker_share_cards_render_path_total{path}` — cards drawn on a cached base or not.
 *  - `kinowo_worker_share_cards_pruned_total{kind,reason}` — deletions by the prune and the budget.
 *  - `kinowo_worker_share_cards_poster_cache_total{result}` — poster cache hits and misses.
 *  - `kinowo_worker_share_cards_poster_fetch_total{result,reason}` — a miss's download + shrink, ok or failed and why.
 *  - `kinowo_worker_share_cards_poster_load_total{attempt,result}` — the same miss once per FILM: did any candidate
 *    work, on the film's first load or on the backfill's re-try of a card drawn without one.
 *  - `kinowo_worker_share_cards_rescrape_total{outcome}` — Facebook re-scrape requests, one per city page.
 *  - `kinowo_worker_share_cards_rescrape_waiting` — the country's pages waiting in the fleet's
 *    re-scrape queue ([[FacebookRescrapeDrain]]). Read from the shared queue: `max by (country)`.
 *  - `kinowo_worker_share_cards_facebook_app_usage` — how much of the app's hourly allowance Facebook
 *    said was spent, on the country's latest re-scrape: what [[FacebookRescrapeDrain]] paces on.
 */
object ShareCardMetrics {
  object Outcome {
    val Rendered = "rendered"; val Existing = "existing"; val Failed = "failed"
    /** Every poster failed: a card without one, kept until a poster works (see ShareCardBackfill). */
    val RenderedNoPoster = "rendered_no_poster"
    /** A newer request replaced these inputs before their render ran: nothing drawn. */
    val Superseded = "superseded"
    val all: Seq[String] = Seq(Rendered, RenderedNoPoster, Existing, Failed, Superseded)
  }
  object PruneReason {
    val Retired = "retired"; val Budget = "budget"; val Temp = "temp"
    val all: Seq[String] = Seq(Retired, Budget, Temp)
  }
  /** How a rendered card was drawn — see [[ShareCardService.render]]. */
  object Path {
    val BaseHit = "base_hit"; val BaseRebuild = "base_rebuild"; val Full = "full"
    val all: Seq[String] = Seq(BaseHit, BaseRebuild, Full)
  }
  /** How a city card's render ended — see [[CityCardService.render]]. */
  object CityOutcome {
    val Rendered = "rendered"; val Unchanged = "unchanged"; val Refused = "refused"; val Failed = "failed"
    val all: Seq[String] = Seq(Rendered, Unchanged, Refused, Failed)
  }
  object RescrapeOutcome {
    val Sent = "sent"; val Failed = "failed"; val Disabled = "disabled"
    /** Facebook named its rate limit: the fleet's quota waits, the page goes back. */
    val RateLimited = "rate_limited"
    val all: Seq[String] = Seq(Sent, Failed, RateLimited, Disabled)
  }

  final class Series(countryCodes: Seq[String], registry: PrometheusRegistry) {
    private[ShareCardMetrics] val bytes: Gauge = Gauge.builder().name("kinowo_worker_share_cards_bytes")
      .help("Bytes in the country's share-card directory by kind (card, poster, base), temp files included. Read from the directory: max by country across replicas.")
      .labelNames("country", "kind").register(registry)
    private[ShareCardMetrics] val files: Gauge = Gauge.builder().name("kinowo_worker_share_cards_files")
      .help("Files in the country's share-card directory by kind (card, poster, base).")
      .labelNames("country", "kind").register(registry)
    private[ShareCardMetrics] val currentBytes: Gauge = Gauge.builder().name("kinowo_worker_share_cards_current_bytes")
      .help("Bytes no pruner may delete, by kind: the card, base and poster of every film web_movies points a card at (in the daily prune: of films on screen).")
      .labelNames("country", "kind").register(registry)
    private[ShareCardMetrics] val budget: Gauge = Gauge.builder().name("kinowo_worker_share_cards_budget_bytes")
      .help("The country's share-card disk budget (KINOWO_SHARE_CARD_BUDGET_MB), cards, posters and bases together.")
      .labelNames("country").register(registry)
    private[ShareCardMetrics] val coverage: Gauge = Gauge.builder().name("kinowo_worker_share_cards_coverage_ratio")
      .help("Films on screen whose share card for their current inputs exists, over films on screen.")
      .labelNames("country").register(registry)
    private[ShareCardMetrics] val renders: Counter = Counter.builder().name("kinowo_worker_share_cards_render")
      .help("Share-card render attempts by outcome (rendered, rendered_no_poster, existing, failed, superseded) and reason (new_film, backfill, or the input part that moved).")
      .labelNames("country", "outcome", "reason").register(registry)
    private[ShareCardMetrics] val paths: Counter = Counter.builder().name("kinowo_worker_share_cards_render_path")
      .help("Cards drawn, by how: base_hit (a cached base plus the badges — a ratings change), base_rebuild (the base redrawn from the cached poster), full (a posterless card, drawn whole).")
      .labelNames("country", "path").register(registry)
    private[ShareCardMetrics] val pruned: Counter = Counter.builder().name("kinowo_worker_share_cards_pruned")
      .help("Share-card files deleted, by kind and reason (retired = a film gone from the read model or the screens, budget, temp = an abandoned write).")
      .labelNames("country", "kind", "reason").register(registry)
    private[ShareCardMetrics] val posterCache: Counter = Counter.builder().name("kinowo_worker_share_cards_poster_cache")
      .help("Poster-cache lookups for a render: hit (a cached slot used) or miss (fetched).")
      .labelNames("country", "result").register(registry)
    private[ShareCardMetrics] val posterFetch: Counter = Counter.builder().name("kinowo_worker_share_cards_poster_fetch")
      .help("Poster fetch + decode on a cache miss per candidate URL: ok, or failed with why (http_4xx, http_5xx, timeout, too_large, decode_error, vips_cap, progressive_estimate, …).")
      .labelNames("country", "result", "reason").register(registry)
    private[ShareCardMetrics] val posterLoad: Counter = Counter.builder().name("kinowo_worker_share_cards_poster_load")
      .help("A film's poster on a cache miss, once per FILM: ok when any candidate URL worked, failed when none did (the film's card is then drawn without one). attempt: first, or retry (the backfill re-trying a card drawn without its poster). poster_fetch counts the URLs.")
      .labelNames("country", "attempt", "result").register(registry)
    private[ShareCardMetrics] val rescrapes: Counter = Counter.builder().name("kinowo_worker_share_cards_rescrape")
      .help("Facebook re-scrape requests, one per film page, drained from the fleet-wide queue: sent, failed (refused, retried alone up to 5 times), rate_limited (the fleet's quota waits an hour), or disabled (a film asked for with no app credentials or fleet database).")
      .labelNames("country", "outcome").register(registry)
    private[ShareCardMetrics] val rescrapesWaiting: Gauge = Gauge.builder().name("kinowo_worker_share_cards_rescrape_waiting")
      .help("The country's film pages waiting in the fleet's Facebook re-scrape queue. Read from the shared queue: max by country across replicas.")
      .labelNames("country").register(registry)
    private[ShareCardMetrics] val appUsage: Gauge = Gauge.builder().name("kinowo_worker_share_cards_facebook_app_usage")
      .help("Facebook's X-App-Usage on the country's latest re-scrape: the highest share (%) of the app's hourly allowance spent. One app for the whole fleet; from 75% the fleet's re-scrapes wait five minutes, doubled for every point over, up to an hour.")
      .labelNames("country").register(registry)

    private[ShareCardMetrics] val volumeFree: Gauge = Gauge.builder().name("kinowo_worker_share_cards_volume_free_bytes")
      .help("Free bytes on the volume holding the country's share-card directory, as the janitor last read them.")
      .labelNames("country").register(registry)
    private[ShareCardMetrics] val volumeSize: Gauge = Gauge.builder().name("kinowo_worker_share_cards_volume_size_bytes")
      .help("Size of the volume holding the country's share-card directory.")
      .labelNames("country").register(registry)
    private[ShareCardMetrics] val minimumFree: Gauge = Gauge.builder().name("kinowo_worker_share_cards_min_free_bytes")
      .help("The free space the share cards leave on their volume (KINOWO_SHARE_CARD_MIN_FREE_MB): below it no new file is written.")
      .labelNames("country").register(registry)
    private[ShareCardMetrics] val refused: Counter = Counter.builder().name("kinowo_worker_share_cards_refused")
      .help("New share-card files refused by the directory's cap (over its budget, or the volume under its free-space floor), by kind.")
      .labelNames("country", "kind").register(registry)
    private[ShareCardMetrics] val cityCoverage: Gauge = Gauge.builder().name("kinowo_worker_share_cards_city_coverage_ratio")
      .help("The country's city cards rendered within the last two weeks (its home card: four), over all of them.")
      .labelNames("country").register(registry)
    private[ShareCardMetrics] val cityRenders: Counter = Counter.builder().name("kinowo_worker_share_cards_city_render")
      .help("City and home share-card renders by outcome: rendered, unchanged (the same picture: only its date moved), refused (no room for a new card), failed.")
      .labelNames("country", "outcome").register(registry)

    for c <- countryCodes do {
      for k <- ShareCardStore.Kind.all do { bytes.labelValues(c, k); files.labelValues(c, k); currentBytes.labelValues(c, k) }
      budget.labelValues(c)
      for o <- Outcome.all; r <- ShareCardReason.all do renders.labelValues(c, o, r)
      Path.all.foreach(paths.labelValues(c, _))
      for k <- ShareCardStore.Kind.all; r <- PruneReason.all do pruned.labelValues(c, k, r)
      for r <- Seq("hit", "miss") do posterCache.labelValues(c, r)
      posterFetch.labelValues(c, "ok", PosterFailure.None)
      PosterFailure.all.foreach(posterFetch.labelValues(c, "failed", _))
      for a <- Seq("first", "retry"); r <- Seq("ok", "failed") do posterLoad.labelValues(c, a, r)
      RescrapeOutcome.all.foreach(rescrapes.labelValues(c, _))
      rescrapesWaiting.labelValues(c)
      volumeFree.labelValues(c); volumeSize.labelValues(c); minimumFree.labelValues(c)
      ShareCardStore.Kind.all.foreach(refused.labelValues(c, _))
      CityOutcome.all.foreach(cityRenders.labelValues(c, _))
      // Readings nothing has taken yet: NaN, which no threshold crosses, until the first re-scrape and city sweep. The
      // film coverage is not seeded: it is withdrawn while no film on screen is tracked, and ShareCardCoverageAbsent
      // pages on that absence.
      appUsage.labelValues(c).set(Double.NaN)
      cityCoverage.labelValues(c).set(Double.NaN)
    }

    def forCountry(code: String): ShareCardMetrics = new ShareCardMetrics(code, Some(this))

    /** Test seam: the coverage gauge's current value. */
    private[sharecards] def coverageFor(country: String): Double = coverage.labelValues(country).get()
    /** Test seam: the coverage sample the registry exposes for `country`, if it exposes one. */
    private[sharecards] def coverageSample(country: String): Option[Double] = {
      import scala.jdk.CollectionConverters.*
      coverage.collect().getDataPoints.asScala.find(point => Option(point.getLabels.get("country")).contains(country)).map(_.getValue)
    }
    /** Test seam: how many cards were drawn by `path`. */
    private[sharecards] def pathCount(country: String, path: String): Double = paths.labelValues(country, path).get()
    /** Test seam: how many poster fetches ended `ok` or failed. */
    private[sharecards] def posterFetchCount(country: String, reason: String): Double =
      posterFetch.labelValues(country, if reason == PosterFailure.None then "ok" else "failed", reason).get()
    /** Test seam: how many films' poster loads ended `ok` or failed. */
    private[sharecards] def posterLoadCount(country: String, ok: Boolean, attempt: PosterAttempt): Double =
      posterLoad.labelValues(country, ShareCardMetrics.attemptLabel(attempt), if ok then "ok" else "failed").get()
    /** Test seam: renders counted by outcome and reason. */
    private[sharecards] def rescrapeCount(country: String, outcome: String): Double = rescrapes.labelValues(country, outcome).get()
    /** Test seam: the country's pages waiting in the fleet's re-scrape queue. */
    private[sharecards] def rescrapesWaitingFor(country: String): Double = rescrapesWaiting.labelValues(country).get()
    /** Test seam: Facebook's latest app usage as the country read it. */
    private[sharecards] def appUsageFor(country: String): Double = appUsage.labelValues(country).get()
    /** Test seam: the city coverage gauge's current value. */
    private[sharecards] def cityCoverageFor(country: String): Double = cityCoverage.labelValues(country).get()
    /** Test seam: city renders counted by outcome. */
    private[sharecards] def cityRenderCount(country: String, outcome: String): Double = cityRenders.labelValues(country, outcome).get()
    /** Test seam: new files refused, by kind. */
    private[sharecards] def refusedCount(country: String, kind: String): Double = refused.labelValues(country, kind).get()
    /** Test seam: the volume gauges (free, size, floor). */
    private[sharecards] def volumeFor(country: String): (Double, Double, Double) =
      (volumeFree.labelValues(country).get(), volumeSize.labelValues(country).get(), minimumFree.labelValues(country).get())
    /** Test seam: a directory gauge's (bytes, files) for `kind`. */
    private[sharecards] def directoryFor(country: String, kind: String): (Double, Double) =
      (bytes.labelValues(country, kind).get(), files.labelValues(country, kind).get())
    private[sharecards] def renderCount(country: String, outcome: String, reason: String): Double = renders.labelValues(country, outcome, reason).get()
  }

  /** Records nothing — for specs that don't assert on metrics. */
  def noop: ShareCardMetrics = new ShareCardMetrics("xx", None)

  private def attemptLabel(attempt: PosterAttempt): String = if attempt == PosterAttempt.Retry then "retry" else "first"
}

/** One country's view of [[ShareCardMetrics.Series]]. */
final class ShareCardMetrics private[sharecards] (country: String, series: Option[ShareCardMetrics.Series]) {
  def render(outcome: String, reasons: Seq[String]): Unit =
    series.foreach(s => reasons.foreach(reason => s.renders.labelValues(country, outcome, reason).inc()))
  def renderPath(path: String): Unit = series.foreach(_.paths.labelValues(country, path).inc())
  def pruned(kind: String, reason: String): Unit = series.foreach(_.pruned.labelValues(country, kind, reason).inc())
  def posterCache(held: Option[?]): Unit = series.foreach(_.posterCache.labelValues(country, if held.isDefined then "hit" else "miss").inc())
  /** A poster fetch's outcome: [[PosterFailure.None]] for one that worked, else why it failed. */
  def posterFetch(reason: String): Unit =
    series.foreach(_.posterFetch.labelValues(country, if reason == PosterFailure.None then "ok" else "failed", reason).inc())
  /** A film's poster load on a cache miss: did any of its candidates work — on its first load, or a
   *  `retry` of a card drawn without one (a set that fails again by nature, so the alert leaves it out). */
  def posterLoad(result: PosterLoadResult, attempt: PosterAttempt): Unit = result match {
    case PosterLoadResult.Succeeded    => series.foreach(_.posterLoad.labelValues(country, ShareCardMetrics.attemptLabel(attempt), "ok").inc())
    case PosterLoadResult.Failed       => series.foreach(_.posterLoad.labelValues(country, ShareCardMetrics.attemptLabel(attempt), "failed").inc())
    case PosterLoadResult.NotAttempted => ()
  }
  def rescrape(outcome: String): Unit = series.foreach(_.rescrapes.labelValues(country, outcome).inc())
  def appUsage(percent: Int): Unit = series.foreach(_.appUsage.labelValues(country).set(percent.toDouble))
  def rescrapesWaiting(pages: Long): Unit = series.foreach(_.rescrapesWaiting.labelValues(country).set(pages.toDouble))
  def coverage(ratio: Double): Unit = series.foreach(_.coverage.labelValues(country).set(ratio))
  /** No film on screen to measure: the sample is removed, so the series goes absent rather than hold a stale ratio. */
  def coverageUnknown(): Unit = series.foreach(_.coverage.remove(country))

  def cityRender(outcome: String): Unit = series.foreach(_.cityRenders.labelValues(country, outcome).inc())
  def cityCoverage(ratio: Double): Unit = series.foreach(_.cityCoverage.labelValues(country).set(ratio))
  def refused(kind: String): Unit = series.foreach(_.refused.labelValues(country, kind).inc())

  /** The volume under the directory as the janitor last read it, and the floor the writes keep. */
  def volume(freeBytes: Long, sizeBytes: Option[Long], minimumFreeBytes: Long): Unit =
    series.foreach { s =>
      s.volumeFree.labelValues(country).set(freeBytes.toDouble)
      sizeBytes.foreach(size => s.volumeSize.labelValues(country).set(size.toDouble))
      s.minimumFree.labelValues(country).set(minimumFreeBytes.toDouble)
    }

  /** The directory's state as the janitor last measured it. */
  def directory(bytesByKind: Map[String, Long], filesByKind: Map[String, Long], currentByKind: Map[String, Long], budgetBytes: Long): Unit =
    series.foreach { s =>
      ShareCardStore.Kind.all.foreach { kind =>
        s.bytes.labelValues(country, kind).set(bytesByKind.getOrElse(kind, 0L).toDouble)
        s.files.labelValues(country, kind).set(filesByKind.getOrElse(kind, 0L).toDouble)
        s.currentBytes.labelValues(country, kind).set(currentByKind.getOrElse(kind, 0L).toDouble)
      }
      s.budget.labelValues(country).set(budgetBytes.toDouble)
    }
}
