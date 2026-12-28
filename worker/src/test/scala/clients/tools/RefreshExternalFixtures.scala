package clients.tools

import tools.HttpFetch

import scala.util.Try

/** Refreshes ONLY the external-metadata fixtures (Filmweb / Metacritic / Rotten
 *  Tomatoes / IMDb / TMDB) whose request URL CHANGED after the title→search-query
 *  pipeline change — without re-scraping or drifting the pinned `08-06-2026`
 *  cinema corpus.
 *
 *  Mechanism ([[RecordMissingFetch]]): the cinema scrapes replay from the pinned
 *  fixtures (a missing cinema fixture still throws, so the corpus can't grow or
 *  drift), the cut-over boot (`bootCutover()`: scrape → identity projection →
 *  its enrichment) computes each film's `searchTitle`, and the enrichment
 *  sync fires the resulting queries. A query that already has a fixture replays
 *  byte-identical (untouched — no drift to today's ratings); only a query with NO
 *  fixture, and only on an external-metadata host, hits the live API and is
 *  recorded. So the diff is exactly the handful of new-query fixtures.
 *
 *  Run (needs `TMDB_API_KEY` in the env; the other four are key-less):
 *
 *    secrets run movies TMDB_API_KEY -- sbt 'worker/Test/runMain clients.tools.RefreshExternalFixtures'
 *
 *  Then regenerate the snapshots (`PageSnapshotSpec`, `FilmScheduleEndToEndSpec`)
 *  and commit the new external fixtures alongside the production change. */
object RefreshExternalFixtures {
  def main(args: Array[String]): Unit = {
    // Its wiring may tunnel through the residential proxy — see ProxyTunnelAuthentication.
    tools.ProxyTunnelAuthentication.BasicAllowed.applyToJvm()
    tools.IssuerCertificateFetching.Enabled.applyToJvm()
    new RefreshExternalFixtures().run()
  }
}

/** The refresh wiring — an instance `main` builds, so its lazily built fetches and clients
 *  are the run's own rather than object state. */
final class RefreshExternalFixtures extends tools.FixtureTestWiring("08-06-2026") {
  // Live-record on a fixture miss ONLY for these external-metadata hosts; every
  // cinema host stays strict replay (a miss throws), pinning the corpus.
  // A `def`, not a `val`: `httpFetch` (overriding the parent's lazy val) is forced
  // during the parent `WorkerWiring` construction — before this subclass's vals
  // initialize — so a `val` here would still be null when `RecordMissingFetch`
  // captures it, and `recordable` would NPE on the first fixture miss.
  private def ExternalHosts = Set(
    "themoviedb.org", "filmweb.pl", "rottentomatoes.com", "imdb.com", "metacritic.com"
  )

  override lazy val httpFetch: HttpFetch      = new RecordMissingFetch(fixture, ExternalHosts)
  override lazy val multikinoFetch: HttpFetch = httpFetch
  override lazy val biletynaFetch: HttpFetch  = httpFetch
  override lazy val tmdbClient: clients.TmdbClient =
    new clients.HttpTmdbClient(httpFetch, apiKey = _root_.settings.ProcessConfiguration.resolve().tmdbApiKey, bodies = new _root_.tools.JsonBodies)

  def run(): Unit = {
    bootCutover()
    val rows = movieCache.snapshot()
    println(s"Refresh: enriching ${rows.size} rows (live only for missing external queries)…")
    val done = new java.util.concurrent.atomic.AtomicInteger(0)
    rows.foreach { row =>
      Try(fullySyncOne(row.title, row.year)) match {
        case scala.util.Success(_)  => { done.incrementAndGet(); () }
        case scala.util.Failure(ex) => println(s"  FAIL '${row.title}' (${row.year.fold("?")(_.toString)}): ${ex.getMessage}")
      }
    }
    println(s"Refresh: done — ${done.get}/${rows.size} rows enriched.")
    movieRepository.close()
  }
}
