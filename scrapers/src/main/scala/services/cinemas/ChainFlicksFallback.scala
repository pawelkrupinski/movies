package services.cinemas

import models.FlicksCinemaSlug
import services.cinemas.common.FlicksMarket

/**
 * The Flicks aggregator FALLBACK a chain venue whose own-site scraper is the catalogue
 * primary keeps — the mirror of the Polish own-site→Filmweb setup.
 *
 * `CinemaScraperCatalog.flicksFallbackSlugs` exposes the venues that keep one to
 * `WorkerWiring`, which builds a fallback `FlicksClient` on demand when a chain venue's
 * own scrape has been failing for the grace window. Only US chain venues keep one
 * (flicks.us): flicks.co.uk is no longer scraped (the owner, 2026-12-03, Record scrape
 * fixtures #226/#227 — it 403s every route since 2026-12-02), so no UK venue falls back.
 */
object ChainFlicksFallback {

  /** Which Flicks MARKET a venue's fallback slug belongs to, alongside the slug.
   *  The ccTLDs are separate sites on separate Cloudflare zones, so a fallback has
   *  to name which one it means — a US venue looked up on `flicks.co.uk` would 404. */
  case class FlicksFallback(market: FlicksMarket, slug: FlicksCinemaSlug)
}
