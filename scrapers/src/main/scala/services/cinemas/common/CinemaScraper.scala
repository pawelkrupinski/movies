package services.cinemas.common

import java.net.URI
import java.util.Locale

import models.{Cinema, CinemaMovie}
import models.EmptyListing

/**
 * Single contract every cinema-source obeys: a name (`cinema`), a thunk
 * (`fetch`) that produces the films currently scheduled at that cinema, and
 * the set of HTTP hosts that scrape touches (`scrapeHosts`).
 *
 * Adding a new cinema is a new `CinemaScraper` instance wired in
 * `CinemaScraperCatalog` — the scrape scheduling (`ScrapeReaper`) doesn't
 * change (CLAUDE.md OCP guidance). Per-cinema
 * clients implement this directly when they map 1:1 to a cinema; the
 * Cinema City client maps 1:N (Plaza + Kinepolis), so a thin
 * `CinemaCityScraper` wrapper captures the per-cinema parameters.
 *
 * `scrapeHosts` is the single source of truth for "which hosts belong to a
 * cinema scrape". `UptimeSampling` reads the union of every scraper's
 * `scrapeHosts` (via `CinemaScraperCatalog.scrapeHosts`) and suppresses
 * per-host uptime rows for them — the cinema's health is already tracked
 * under its `displayName` by `UptimeRecordingScraper`, so a second per-host row
 * would be a duplicate that lands in the uptime page's "Other" bucket. Because
 * the method is abstract, a newly-added cinema client can't compile without
 * declaring its host(s), so a new cinema can never silently leak into "Other".
 * Derive it from the same base-URL constant the client fetches with (via
 * `CinemaScraper.hostsOf`) rather than re-spelling the host, so the two can't
 * drift.
 */
trait CinemaScraper extends VenueFilmPages {
  def cinema: Cinema
  def fetch()(using ledger: ListingLedger): Seq[CinemaMovie]
  def scrapeHosts: Set[String]

  /** How many times the production wrapper (`RetryingCinemaScraper`) attempts
   *  this cinema before giving up on a tick. The default 3 suits a normal
   *  upstream — one transient blip per refresh recovers on a retry. A cinema
   *  whose origin *flaps* (frequent but CHEAP, fast-failing errors) overrides
   *  this higher: extra independent attempts cost almost nothing when each
   *  failure returns in well under a second, and together they span enough
   *  wall-clock to ride out the upstream's bad windows so the cinema doesn't
   *  drop out of the cache. Don't raise it for upstreams that fail *slowly*
   *  (sockets that hang to the 30s request timeout) — there each extra attempt
   *  is a 30s tax on the tick. `WorkerWiring` clamps this to its attempt
   *  ceiling, so the fixture-replay test wiring can still force a single
   *  no-retry attempt for every cinema. */
  def maxFetchAttempts: Int = 3

  /** True for a venue whose only source was retired ([[RetiredSourceScraper]]): kept with its data, never scheduled
   *  (`ScrapeWiring.cinemaScrapers`) until it gets a scraper of its own. */
  def awaitingSource: Boolean = false

  /** What feeds the listing this scraper reads — the venue's own source, a chain's network or Filmweb
   *  ([[ListingFeed]]). Only a venue fed by its own source gets the Filmweb fallback (`FallbackEligibility`), and
   *  one fed only by Filmweb is a migration candidate (`ScrapeWiring.filmwebOnlyCinemas`). Defaults to
   *  [[ListingFeed.OwnSource]] — every ordinary single-venue scraper. */
  def listingFeed: ListingFeed = ListingFeed.OwnSource

  /** The [[ChunkedCinemaScraper]] this venue is scraped through, if it is scraped in chunks (`ChunkScrapePlanner`'s
   *  fan-out, each chunk its own bounded task) rather than in one `fetch()`: a chunked scraper itself, and through a
   *  decorator its delegate's. The ONE answer both the chunk routing (`ChunkScrapeWiring.chunkScrapers`) and the
   *  per-scrape timeout (`ScrapeWiring.cinemaScrapers`) read, so the two can never disagree about a venue. */
  def chunkedScraper: Option[ChunkedCinemaScraper] = None

  /** Whether `fetch()` returned the venue's WHOLE listing as far as the scraper's own
   *  structure knows — [[ListingStructure.Partial]] for a chunked scrape reduced from some of its
   *  date-chunks. Only the shared wrappers in this package answer it; a client never does
   *  (`ListingCompletenessSpec`). A page that failed to read makes a listing incomplete on top
   *  of this, decided from the read outcomes ([[ListingReads]], [[Scraped.complete]]). The
   *  cache skips its prune on a short listing, so a film that merely wasn't looked at is not
   *  mistaken for one that stopped screening. */
  def listingStructure: ListingStructure = ListingStructure.Whole

  /** What an EMPTY `fetch()` means: [[EmptyListing.NoScheduleListed]] when it is the venue's own
   *  source affirmatively listing no schedule — its page parsed, and says it has nothing on (a
   *  drive-in closed for the season) — rather than an empty result nothing vouches for, which is
   *  just as often a parser that stopped matching. Vouched only where the client can tell the two
   *  apart (a chunked plan answering [[ChunkPlan.NoScheduleListed]]). Archived with the attempt,
   *  so the content census can leave a closed venue out of its stale count while still counting a
   *  silent parser break. */
  def emptyListing: EmptyListing = EmptyListing.Unvouched

  /** The client a venue is scraped by, as the /uptime marker names it (`CinemaClientMarkers`): the scraper's own
   *  class by default (`FilmwebShowtimesClient`, `RialtoClient`, the per-venue adapter `CinemaCityScraper` for a
   *  multi-venue chain); a venue read off several listings ([[MultiListingScraper]]) names the client reading them,
   *  and a decorator its delegate's. */
  def clientName: String = getClass.getSimpleName

  /** What reads this venue's film pages ([[VenueFilmPages]]): none for a scraper whose listing carries every detail it
   *  has. The ONE answer the worker reads its venue page readers by (`DetailWiring.detailEnrichers`). */
  def filmPageReader: Option[DetailEnricher] = None

  /** This scraper's [[SourceUrlResolving]] capability, if its canonical public page can only be resolved over the
   *  network (a Filmweb venue's `/showtimes/<City>/<Name>-<id>`). Read at boot by [[SourceUrlResolution]]. */
  def sourceUrlResolving: Option[SourceUrlResolving] = None

  /** A public, human-facing page for the venue we scrape — its own repertoire
   *  page for a bespoke own-site client, the Filmweb showtimes page for a
   *  Filmweb-backed venue, the chain's venue page for a multiplex. Surfaced on
   *  /uptime as a link on the cinema name (via a `url:` UptimeMonitor tag) so a
   *  white/red row is one click from its source — the exact "is this venue
   *  really empty, or did we break?" check. `None` when no stable public URL is
   *  known (e.g. an API-only source whose venue id maps to no public page).
   *  Derive it from the same base URL the client already fetches with, so the
   *  link and the scrape can't drift. */
  def sourceUrl: Option[String] = None

  /** The identity of the upstream listing this scraper reads: two scrapers with
   *  the same key scrape the same programme, whatever venue each claims to be.
   *  `CinemaRosterAuditSpec` holds the whole catalog to one scraper per key —
   *  the check that would have caught Braniewo's Baszta reading Środa
   *  Wielkopolska's bilety24 organiser under a different slug.
   *
   *  Defaults to [[sourceUrl]] without its scheme, `www.` or trailing slash.
   *  Override where that URL is absent (an API-only chain venue, keyed by the
   *  chain's own venue id) or does not identify the listing by itself: an
   *  id-routed page whose slug is decoration, or one portal serving two venues
   *  told apart by a title prefix. `None` only for a scraper with no upstream
   *  identity at all, which the audit refuses. */
  def sourceKey: Option[String] = sourceUrl.map(CinemaScraper.urlKey)

  /** The id a chain's own venue list knows this venue by — Helios's REST
   *  `sourceId`, Cinema City's externalCode, Multikino's cinema id — for the
   *  online roster audit to look the venue up in that list. `None` for a venue
   *  no chain lists. */
  def chainVenueId: Option[ChainVenueId] = None

  /** One scrape as `CinemaScrapeRunner` records it: [[fetch]]'s listing, and whether a
   *  FALLBACK served it rather than this venue's own source. Always its own for every
   *  scraper but `SourceFallbackScraper`, whose tick may be its fallback's. It is the
   *  outermost decorator; one wrapped around it would have to forward this, not re-derive
   *  it from its own `fetch()`. */
  def fetchWithSource(): CinemaScraper.Scraped = {
    val (movies, reads) = ListingReads.during(fetch())
    CinemaScraper.Scraped(movies, viaFallback = false, complete = reads.complete)
  }
}

/** A scraper of one site whose root is also the venue's public page: its [[scrapeHosts]] and [[sourceUrl]] are both
 *  [[siteUrl]]'s, so the host it fetches from and the link /uptime shows cannot drift apart. */
trait SingleSiteScraper extends CinemaScraper {
  protected def siteUrl: String
  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(siteUrl)
  override def sourceUrl: Option[String] = Some(siteUrl)
}

object CinemaScraper {
  /** A scrape's listing, whether a fallback served it, and whether every page it read
   *  answered ([[ListingReads]]) — see [[CinemaScraper.fetchWithSource]]. */
  final case class Scraped(movies: Seq[CinemaMovie], viaFallback: Boolean, complete: Boolean)

  /** Lower-cased hosts of the given URLs, skipping any that don't parse to a
   *  host. The canonical way a scraper derives `scrapeHosts` from the base
   *  URL(s) it already fetches with — no second copy of the host string. */
  def hostsOf(urls: String*): Set[String] =
    urls.flatMap(u => Option(URI.create(u).getHost)).map(_.toLowerCase(Locale.ROOT)).toSet

  private val SchemeAndWww = "^[a-zA-Z][a-zA-Z0-9+.-]*://(www\\.)?".r

  /** A URL as a [[CinemaScraper.sourceKey]]: scheme, a leading `www.` and a
   *  trailing slash dropped, host lower-cased — so `http://www.x.pl/` and
   *  `https://x.pl` name one listing. */
  def urlKey(url: String): String = {
    val bare = SchemeAndWww.replaceFirstIn(url.trim, "").stripSuffix("/")
    val (host, path) = bare.span(_ != '/')
    host.toLowerCase(Locale.ROOT) + path
  }
}
