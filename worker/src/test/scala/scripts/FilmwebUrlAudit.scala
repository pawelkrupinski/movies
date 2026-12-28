package scripts

import services.movies.HydratedMovieCache
import models.StoredMovieRecord



import clients.HttpTmdbClient
import services.enrichment.{FilmwebClient, FilmwebRatings, RatingColumns, RatingSiteFilms, SiteRatings}
import tools.{DaemonExecutors, RealHttpFetch}

import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.ExecutionContextExecutorService
import tools.SpecClock.given

/**
 * Audit + backfill: walk every row in Mongo that has a `filmwebUrl` and
 * re-run the tightened `FilmwebClient.lookup` (canonical-title bar + optional
 * TMDB director check) via `SiteRatings.auditOneSync` over `FilmwebRatings`. The helper replaces
 * the row's URL when the new lookup picks a different canonical id, drops
 * the URL when no candidate clears the bar, otherwise leaves the row alone.
 *
 * Why this is needed: the previous `lookup` had no title acceptance bar — it
 * just picked the year-closest of the top search hits, even when none of
 * them had anything to do with the film. The DB therefore holds Filmweb URLs
 * that point to entirely unrelated films, most visibly on rows where
 * Filmweb is the only available rating link (every other matcher already
 * rejected the same fuzzy hit). CLAUDE.md mandates a backfill whenever
 * ingestion / maintenance logic changes that would produce a different
 * stored value, which is exactly the case here.
 *
 * Output (per CLAUDE.md "Scripts must print what they did"):
 *   - per-row BEFORE → AFTER for changed rows
 *   - sample (10) of dropped + corrected URLs at the end
 *   - throughput summary
 *
 * Run with: sbt "Test/runMain scripts.FilmwebUrlAudit"
 */
object FilmwebUrlAudit {

  private val clock = java.time.Clock.systemUTC()

  def main(args: Array[String]): Unit = {
    val configuration = _root_.settings.ProcessConfiguration.resolve()
    val repository = AmbientMovieRepository.open(configuration, clock)
    if !repository.enabled then {
      println("MONGODB_URI not set — nothing to audit.")
      sys.exit(1)
    }
    val cache   = HydratedMovieCache.over(repository)
    val tmdb    = new HttpTmdbClient(new RealHttpFetch, apiKey = configuration.tmdbApiKey, bodies = new _root_.tools.JsonBodies)
    val filmweb = new FilmwebClient(new RealHttpFetch)
    val ratings = new SiteRatings(cache, new FilmwebRatings(new RatingSiteFilms(tmdb, cache.normalizer), filmweb, cache.normalizer),
      RatingColumns.Filmweb, tools.Stopwatch.System, clock)

    val candidates = repository.findAll()
      .filter(_.record.filmwebUrl.isDefined)
      .sortBy(r => (r.title.toLowerCase(java.util.Locale.ROOT), r.year))
    val Workers = 3  // CLAUDE.md: Filmweb soft-blocks above ~5.
    println(s"${candidates.size} row(s) carry a filmwebUrl — auditing with $Workers workers.\n")

    given executionContext: ExecutionContextExecutorService = DaemonExecutors.boundedEC("fw-audit", Workers)
    val done       = new AtomicInteger(0)
    val total      = candidates.size
    val startedAt  = tools.Stopwatch.start()

    val outcomes = ParallelTasks.all(candidates) { case StoredMovieRecord(title, year, _, _, _) =>
      val outcome = ratings.auditOneSync(title, year)
      val index = done.incrementAndGet()
      outcome match {
        case SiteRatings.Corrected(before, after) =>
          println(f"[$index%4d/$total%4d] CORRECTED $title (${yearLabel(year)})")
          println(s"             before: $before")
          println(s"             after : $after")
        case SiteRatings.Dropped(before) =>
          println(f"[$index%4d/$total%4d] DROPPED   $title (${yearLabel(year)})")
          println(s"             was: $before")
        case SiteRatings.Kept(_) | SiteRatings.NoUrl => () // silent; counted in summary.
      }
      (title, year, outcome)
    }
    executionContext.shutdown()
    repository.close()

    report(outcomes, total, startedAt.seconds, Workers)
  }

  /** The audit's tally, then the first few dropped and corrected rows. */
  private def report(outcomes: Seq[(String, Option[Int], SiteRatings.AuditOutcome)], total: Int, elapsedSec: Double, workers: Int): Unit = {
    val kept      = outcomes.collect { case (_, _, _: SiteRatings.Kept)      => () }
    val corrected = outcomes.collect { case (t, y, c: SiteRatings.Corrected) => (t, y, c) }
    val dropped   = outcomes.collect { case (t, y, d: SiteRatings.Dropped)   => (t, y, d) }
    val noUrl     = outcomes.collect { case (_, _, SiteRatings.NoUrl)        => () }

    val rps        = if elapsedSec > 0 then f"${total / elapsedSec}%.1f" else "—"

    println()
    println(s"════ Summary ════")
    println(s"  Kept (canonical URL still resolves to the same film): ${kept.size}")
    println(s"  Corrected (URL replaced with the right canonical):    ${corrected.size}")
    println(s"  Dropped   (no candidate clears the matching bar):     ${dropped.size}")
    println(s"  NoUrl     (row gone between snapshot and audit):      ${noUrl.size}")
    println(f"  Done in $elapsedSec%.1fs, ~$rps rows/s across $workers workers.")

    val Sample = 10
    if dropped.nonEmpty then {
      println()
      println(s"════ Dropped rows (first $Sample) ════")
      dropped.take(Sample).foreach { case (t, y, d) =>
        println(s"  $t (${yearLabel(y)}) ← ${d.before}")
      }
      if dropped.size > Sample then println(s"  (+ ${dropped.size - Sample} more)")
    }
    if corrected.nonEmpty then {
      println()
      println(s"════ Corrected rows (first $Sample) ════")
      corrected.take(Sample).foreach { case (t, y, c) =>
        println(s"  $t (${yearLabel(y)})")
        println(s"    ${c.before}")
        println(s"    → ${c.after}")
      }
      if corrected.size > Sample then println(s"  (+ ${corrected.size - Sample} more)")
    }
  
  }

  private def yearLabel(y: Option[Int]): String = y.map(_.toString).getOrElse("?")
}
