package services.cinemas

import java.time.Clock

import scala.concurrent.duration.*

import models.*
import services.cinemas.uk.{GlitterfishGuideClient, PicturehouseClient, PicturehouseFilmPages, ScottCinemasClient, CinemaCloudClient}
import services.cinemas.common.{CineamoClient, FlicksClient, FlicksMarket, KinoheldClient, KinoprogrammClient, SecondFeedFacts, WixEventsClient}
import services.cinemas.common.{CinemaScraper, FlicksFilmPages, GatsbyBoxOfficeClient, PageReader, WebediaMarket, WebediaShowtimesClient}
import services.cinemas.de.{ArsenalBerlinClient, GermanFeed, GermanSources, RexSchifferstadtClient}
import services.cinemas.es.{ArtesieteClient, OcineClient, SpanishOwnSourcesData, TaquillaClient, TaquillaVenue}
import services.cinemas.us.{AlamoDrafthouseClient, UsChainVenues, UsIndependentVenues}
import services.titles.TitleNormalizer
import tools.{CachingDetailFetch, HttpFetch, StoredOnlyFetch}

/**
 * The single place that constructs every cinema's live scraper and files them under
 * the page their cinema is on. Extracted out of `modules.wiring.WorkerWiring` so the scraper
 * graph can be built without the worker's Mongo / event-bus / enrichment machinery — a
 * diagnostic such as `diagnostics.FilmwebDiff` needs only `(http) => Seq[CinemaScraper]`,
 * not the whole write composition root.
 *
 * Takes the seams the worker (and its fixture-replay test wiring) vary: the routes each
 * kind of venue fetches through ([[CinemaEgress]]); `venueClock` — which day each venue
 * is on, asked per scrape in the venue's own zone ([[VenueClock]]), Poland's being the
 * date Helios bakes into its REST URLs; the per-chain detail cache; and the title rules.
 * Poland's and the UK's hand-wired venues are [[PolishScraperCatalog]] and
 * [[UkScraperCatalog]]; Germany, Spain and the US are built off their rosters here.
 *
 * Returns RAW scrapers. `WorkerWiring` wraps each in a `RetryingCinemaScraper`
 * (retry) + `UptimeRecordingScraper` (record the outcome) for production scrape
 * ticks; a diagnostic uses them bare.
 */
class CinemaScraperCatalog(
  egress:     CinemaEgress,
  venueClock: VenueClock,
  // Builds the per-chain detail-page cache, taking the chain it is for. The worker
  // injects a Mongo-backed cache so chain detail is deduped across servers; the
  // diagnostic ctor + tests use the in-process CachingDetailFetch. The chain name
  // is not decoration — each chain's cache carries its own TTL, so each needs its own
  // store (see `MongoCachingDetailFetch.collectionName`).
  chainDetailCache: (String, HttpFetch, FiniteDuration) => HttpFetch,
  // The title rules the scrapers below clean their raw titles with. Country-scoped:
  // the " & " → " i " unification is Poland-only, and applying it to a German venue
  // re-keys "Minions & Monster" as `minionsimonster`. `WorkerWiring` passes the rule
  // set for the country it was booted for; the diagnostic ctor defaults to Poland's.
  titles: TitleNormalizer,
  // Each venue's listing as the scrape archive last stored it: what a venue whose second feed failed lends its bare rows
  // from ([[SecondFeedFacts]]). The worker reads its scrape archive; the diagnostic ctor keeps none.
  lastListing: Cinema => scala.util.Try[Seq[CinemaMovie]],
  // Where a feed many venues share is read (biletyna's national feed), so it runs off the scrape that
  // asked and outside that scrape's time budget. The worker passes background threads; the diagnostic
  // ctor and specs read it on the asking thread, as a deterministic replay needs.
  backgroundLoads: java.util.concurrent.Executor
) {

  private val http        = egress.direct
  private val flicksFetch = egress.flicks

  /** Diagnostic ctor (`FilmwebDiff`, `RosterAudit`, the slice and replay tools, specs): the routes
   *  [[CinemaEgress.diagnostic]] builds, and an in-process detail cache. Kept in this shape because
   *  the identity tools compile their files into older refs, where it is the catalog's only door. */
  def this(http: HttpFetch, venueClock: VenueClock, clock: Clock,
           titles: TitleNormalizer = TitleNormalizer.forCountry(Country.default),
           proxyShards: Option[IndexedSeq[HttpFetch]] = None) =
    this(CinemaEgress.diagnostic(http, clock, proxyShards), venueClock, (_, h, ttl) => new CachingDetailFetch(h, ttl), titles, _ => scala.util.Success(Nil),
      CinemaScraperCatalog.OnTheAskingThread)

  /** Poland's hand-wired venues, from each town's venue registry. */
  val poland: PolishScraperCatalog =
    new PolishScraperCatalog(egress, venueClock, chainDetailCache, titles, services.cinemas.pl.venues.PolishTowns.venues, backgroundLoads)

  // ── Flicks ───────────────────────────────────────────────────────────────
  // Through `flicksFetch`, NOT `http`: Cloudflare 403s our datacenter egress on both
  // markets. The UK's flicks.co.uk venues are retired (`UkScraperCatalog`: never
  // scraped, their film pages still read for the listings they hold).
  private def flicks(slug: FlicksCinemaSlug, cinema: Cinema): FlicksClient =
    flicksIn(FlicksMarket.UnitedKingdom, slug, cinema)

  // The US runs on the same Flicks platform as the UK, so it reuses the same
  // client and the same residential egress — only the market (and so the host)
  // differs. It is a SEPARATE hostname, which is what keeps the two markets'
  // pace gates and 429 back-offs independent; see `FlicksMarket`.
  private def flicksUs(slug: FlicksCinemaSlug, cinema: Cinema): FlicksClient =
    flicksIn(FlicksMarket.UnitedStates, slug, cinema)

  private def flicksIn(market: FlicksMarket, slug: FlicksCinemaSlug, cinema: Cinema): FlicksClient =
    FlicksClient.forVenue(flicksFetch, flicksFilmPages, slug, cinema, market, venueClock)

  /** Where every Flicks client — each market's venues, and a chain venue's Flicks fallback — reads its films'
   *  `/movie/<slug>/` pages: one page per FILM per market, the same at every venue listing it, so one cache keyed
   *  by the page URL (market host + slug) serves them all, across worker servers. Through `flicksFetch`, the
   *  residential egress the listings need too. */
  val flicksFilmPages: HttpFetch = chainDetailCache("flicks", flicksFetch, FlicksClient.DetailTtl)

  /** [[flicksFilmPages]]' stored pages and nothing more (the owner, 2026-12-05): Flicks answers every request with a
   *  Cloudflare challenge, so the identity agreement reads the pages already stored and never fetches one. */
  val flicksStoredPages: HttpFetch = chainDetailCache("flicks", StoredOnlyFetch, FlicksClient.DetailTtl)

  /** Where every Picturehouse venue reads its films' pages: one chain-wide cache (keyed by the one page URL a film has)
   *  serves them all, across worker servers. */
  val picturehouseFilmPages: HttpFetch = chainDetailCache("picturehouse", egress.direct, PicturehouseClient.DetailTtl)
  /** Where every Glitterfish (The Light, Parkway) and every Scott Cinemas venue reads its films' pages: one cache each, keyed by
   *  the one URL a platform's film page is read at (`DetailFetchOutcome.ownSitePage`'s `readingHost`), so a film's page is fetched once for the platform. */
  val glitterfishFilmPages: HttpFetch = chainDetailCache("glitterfish", egress.direct, GlitterfishGuideClient.DetailTtl)
  val scottFilmPages: HttpFetch       = chainDetailCache("scott-cinemas", egress.direct, ScottCinemasClient.DetailTtl)
  /** Where every CinemaCloud venue (Olympic Barnes, the Power Station, Selfridges) reads its films' pages: keyed by the page URL
   *  (each venue's own host), so a film's page is fetched once per TTL, not on every scrape. */
  val cinemaCloudFilmPages: HttpFetch = chainDetailCache("cinemacloud", egress.direct, CinemaCloudClient.DetailTtl)
  /** Every market-wide page reader ([[services.cinemas.common.PageReaders]]): each Flicks market's film pages read
   *  through `flicksPages` -- the worker's [[flicksStoredPages]], which never fetches; a replay its recording -- and
   *  Picturehouse's through its chain cache. Registered whatever venue reads what: a listing recorded or kept while its
   *  venue read Flicks keeps its page's facts after every venue of the market moved off Flicks. */
  def pageReaders(flicksPages: HttpFetch): Seq[PageReader] =
    FlicksMarket.all.map(market => new FlicksFilmPages(market, flicksPages, venueClock.today(market.zoneId))) :+
      new PicturehouseFilmPages(picturehouseFilmPages)

  /** The UK's hand-wired venues. */
  val uk: UkScraperCatalog = new UkScraperCatalog(egress, venueClock, flicks, picturehouseFilmPages, glitterfishFilmPages, scottFilmPages, cinemaCloudFilmPages)

  // ── Germany (AlloCiné/Filmstarts website-JSON) ───────────────────────────
  private def filmstarts(theaterId: WebediaTheaterId, cinema: Cinema): WebediaShowtimesClient =
    WebediaShowtimesClient.forVenue(http, WebediaMarket.Germany, theaterId, cinema, venueClock)
  /** A German venue's scraper for one of its sources ([[GermanFeed]]) — its primary in the
   *  catalogue, or a link of its fallback chain (`ScrapeWiring`). */
  def germanFeedScraper(feed: GermanFeed, cinema: Cinema): CinemaScraper = feed match {
    case GermanFeed.Filmstarts(theaterId) => filmstarts(theaterId, cinema)
    case GermanFeed.Cineamo(id)           => new CineamoClient(http, id, cinema, today = venueClock.todayAt(cinema, CineamoClient.Zone))
    case GermanFeed.Kinoheld(venue)       => new KinoheldClient(http, venue, cinema, today = venueClock.todayAt(cinema, KinoheldClient.Zone))
    case GermanFeed.Kinoprogramm(path)    =>
      new KinoprogrammClient(http, path, cinema, today = venueClock.today(KinoprogrammClient.Zone), filmPages = kinoprogrammFilmPages)
    case GermanFeed.WixEvents(page, postcode) =>
      new WixEventsClient(http, page, postcode, TimeZones.Germany, cinema, today = venueClock.todayAt(cinema, TimeZones.Germany))
    case GermanFeed.RexSchifferstadt(page) =>
      new RexSchifferstadtClient(http, page, cinema, today = venueClock.todayAt(cinema, TimeZones.Germany))
    case GermanFeed.ArsenalBerlin =>
      new ArsenalBerlinClient(http, cinema, today = venueClock.todayAt(cinema, TimeZones.Germany))
  }

  /** Each rostered German venue's sources, primary first ([[GermanSources]]: the per-venue
   *  choice `data/germany/scripts/harvest_sources.py` measured). */
  private def germanFeeds(cinema: Cinema): Seq[GermanFeed] =
    GermanSources.of(models.GermanRoster.venueKeyByCinema(cinema), models.GermanRoster.kinoprogrammPathByCinema.get(cinema))

  /** A German venue's primary scraper: its first source's — and where that is Cineamo and the venue sells through
   *  kinoheld too, with kinoheld's facts lent to the showings Cineamo bills bare ([[SecondFeedFacts]]). */
  private def germanPrimary(cinema: Cinema): CinemaScraper = {
    val feeds = germanFeeds(cinema)
    val first = feeds.headOption.getOrElse(throw new IllegalStateException(s"${cinema.displayName} has no German source: venue-sources.json names none"))
    val primary = germanFeedScraper(first, cinema)
    GermanFeed.factsLender(feeds).fold(primary)(kinoheld => new SecondFeedFacts(primary, germanFeedScraper(kinoheld, cinema), lastListing))
  }

  // Germany — data-driven from the full GermanRoster (436 town pages / 1,515 cinemas):
  // one scraper per cinema — its primary source's ([[germanPrimary]]) — keyed by its page.
  private val germanBaseByCity: Map[City, Seq[CinemaScraper]] =
    models.Country.Germany.cities.map { city =>
      city -> city.cinemas.map(germanPrimary)
    }.toMap

  // ── Spain (AlloCiné/SensaCine website-JSON) ──────────────────────────────
  // The SAME client Germany uses, on a different market — so a different HOST,
  // which is what keeps the two countries' pace gates and 429 back-offs
  // independent of each other; see `WebediaMarket`.
  def sensacineScraper(theaterId: WebediaTheaterId, cinema: Cinema): WebediaShowtimesClient = sensacine(theaterId, cinema)
  private def sensacine(theaterId: WebediaTheaterId, cinema: Cinema): WebediaShowtimesClient =
    WebediaShowtimesClient.forVenue(http, WebediaMarket.Spain, theaterId, cinema, venueClock)

  // Ocine venues read the chain's own ticketing server instead — SensaCine had
  // no programme at all for most of them, and does not list some at all; see
  // `data/spain/ocine.json` for which and why. Plain `http`: the servers sit
  // behind no bot wall.
  private def ocine(ticketingSlug: String, cinema: Cinema): OcineClient =
    new OcineClient(http, ticketingSlug, cinema, today = venueClock.todayAt(cinema, OcineClient.Zone))

  // Chain multiplexes SensaCine lists no programme for read taquilla.com instead,
  // the aggregator that sells their tickets — measured per venue by
  // `data/spain/scripts/harvest_taquilla.py`; see `data/spain/taquilla.json`.
  private def taquilla(venue: TaquillaVenue, cinema: Cinema): TaquillaClient =
    new TaquillaClient(http, venue, cinema, today = venueClock.todayAt(cinema, TaquillaClient.Zone))

  // Artesiete venues read the chain's own venue page — two months of sessions with
  // room and format, against SensaCine's weeks; see `data/spain/artesiete.json`.
  private def artesiete(page: String, cinema: Cinema): ArtesieteClient =
    new ArtesieteClient(http, page, cinema)

  /** A SensaCine-listed Spanish venue's scraper: its chain's own page or taquilla.com
   *  where [[SpanishOwnSourcesData]] names one, SensaCine otherwise. */
  private def spanishListed(theaterId: WebediaTheaterId, cinema: Cinema): CinemaScraper =
    SpanishOwnSourcesData.artesiete.get(theaterId).map(artesiete(_, cinema))
      .orElse(SpanishOwnSourcesData.taquilla.get(theaterId).map(taquilla(_, cinema)))
      .getOrElse(sensacine(theaterId, cinema))

  // Spain — data-driven from the full SpanishRoster (240 town pages / 597 cinemas):
  // one scraper per cinema, keyed by its page — the venue's own chain server where the
  // roster names one, then its chain's own page or taquilla.com where
  // `SpanishOwnSourcesData` names one, SensaCine otherwise.
  private val spanishBaseByCity: Map[City, Seq[CinemaScraper]] =
    models.Country.Spain.cities.map { city =>
      city -> city.cinemas.map { c =>
        models.SpanishRoster.ocineServerByCinema.get(c).map(ocine(_, c))
          .getOrElse(spanishListed(models.SpanishRoster.theaterIdByCinema(c), c))
      }
    }.toMap

  // ── United States (chain-primary, Flicks for the rest) ───────────────────
  // Data-driven from the full UsRoster (1,995 town and cluster pages / 4,999 cinemas):
  // one scraper per cinema, keyed by the PAGE slug City.slug uses.
  //
  // A venue named in `UsChainVenues` gets its CHAIN'S OWN site as the primary and
  // keeps flicks.us as the fallback (below); one named in `UsIndependentVenues` gets
  // its own site with no fallback (Flicks dropped it, or files another venue's feed under it); every other venue is flicks.us
  // primary as before, its slug from UsRoster.flicksSlugByCinema. Same client and
  // same residential egress as the UK for the Flicks leg — only the market
  // differs, which is what keeps the two markets' pace gates and 429 back-offs
  // independent (see FlicksMarket).
  //
  // WHY THESE CHAINS AND NOT THE OTHERS. Moving a venue off the aggregator is only
  // safe if the chain's own feed advertises AT LEAST as much of the programme:
  // `MovieCache`'s scrape-prune reads a film's absence from a complete listing as
  // "it stopped screening", so a shorter-horizon primary DELETES the advance-sale
  // tail on every successful scrape (see ScrapeHorizon — it cost the UK its whole
  // event programme once already). All three chains here were measured against
  // flicks.us on the same venues on 2026-08-30 and each reached the same furthest
  // date or better, with equal or more populated days. Regal and AMC were measured
  // too, but their own sites answer only US IPs, so both stay on flicks.us
  // (see `RegalClient` / `AmcClient`, unwired). The other four US mid-tier chains are NOT here, and
  // neither is Cinemark (38-193 days SHORTER than flicks on all 20 venues
  // measured) — `UsChainVenues` names each one and why.
  //
  // Alamo reaches our datacenter egress directly (no Cloudflare challenge from it
  // on 2026-08-30), as do both Webedia hosts — so all three use `http`, not the
  // residential `flicksFetch` the Flicks leg needs.
  /** Alamo's per-show detail, shared by all 40 venues: one show body per TTL, whichever venue asks first.
   *  Public because the identity's catalogue-link reader reads the same bodies. */
  val alamoDetailHttp: HttpFetch = chainDetailCache("alamo-drafthouse", http, AlamoDrafthouseClient.DetailTtl)
  private def alamo(venue: UsChainVenues.AlamoVenue, cinema: Cinema): AlamoDrafthouseClient =
    new AlamoDrafthouseClient(http, alamoDetailHttp, venue.slug, cinema, today = venueClock.today(venue.zoneId))
  private def webedia(baseUrl: String, venue: UsChainVenues.WebediaVenue, cinema: Cinema): GatsbyBoxOfficeClient =
    new GatsbyBoxOfficeClient(http, baseUrl, venue.theaterId, cinema,
      timeZone = venue.zoneId, venuePath = Some(venue.venuePath), today = venueClock.today(venue.zoneId),
      ageRatings = services.cinemas.common.GatsbyBoxOfficeParser.MpaCertificates,
      release = services.cinemas.common.GatsbyBoxOfficeParser.BrandRelease.UpperBound)

  /** The chain-primary scraper for a US venue, or `None` when it stays on Flicks.
   *
   *  The chains key off the venue's DISPLAY NAME (their own rosters name venues,
   *  not slugs), an exact lookup — a venue absent from every map falls through to
   *  Flicks, which is the correct answer for the chain locations whose operator no
   *  longer lists them. */
  private def usChainScraper(cinema: Cinema): Option[CinemaScraper] = {
    val name = cinema.displayName
    UsChainVenues.alamoDrafthouse.get(name).map(alamo(_, cinema))
      .orElse(UsChainVenues.showcaseUs.get(name).map(webedia(GatsbyBoxOfficeClient.ShowcaseUsBaseUrl, _, cinema)))
      .orElse(UsChainVenues.landmark.get(name).map(webedia(GatsbyBoxOfficeClient.LandmarkBaseUrl, _, cinema)))
  }

  /** The own-site primary for a US independent Flicks no longer lists (or lists another
   *  venue's programme for), or `None`.
   *  No Flicks fallback: see `UsIndependentVenues`. Its own site answers our
   *  datacenter egress directly (200 from the fleet, 2026-10-12), so plain `http`. */
  private def usIndependentScraper(cinema: Cinema): Option[CinemaScraper] = {
    val zone = VenueClock.zoneOf(cinema, TimeZones.UsEastern)
    UsIndependentVenues.scraperFor(http, cinema, zone, venueClock.today(zone))
  }


  private val usBaseByCity: Map[City, Seq[CinemaScraper]] =
    models.Country.UnitedStates.cities.map { city =>
      city -> city.cinemas.map { c =>
        usChainScraper(c).orElse(usIndependentScraper(c)).getOrElse(flicksUs(models.UsRoster.flicksSlugByCinema(c), c))
      }
    }.toMap

  /** US chain venues → the flicks.us slug they keep as their FALLBACK.
   *
   *  Derived from the same `UsRoster.flicksSlugByCinema` their Flicks primary used
   *  to be built from, rather than restated in a table: a US venue is a runtime
   *  object with no case-object name to write down, and deriving means the primary
   *  and the fallback cannot drift apart about which venue they mean. */
  private val usFlicksFallback: Map[Cinema, ChainFlicksFallback.FlicksFallback] =
    models.Country.UnitedStates.cities.flatMap(_.cinemas)
      .filter(c => usChainScraper(c).isDefined)
      .flatMap(c => models.UsRoster.flicksSlugByCinema.get(c)
        .map(slug => c -> ChainFlicksFallback.FlicksFallback(FlicksMarket.UnitedStates, slug)))
      .toMap

  /** Every city's scrapers, keyed by the CITY — never its slug, which only means
   *  something within a country (`york` is a UK page and a US one).
   *
   *  The hand-wired ones (Poland's and the UK's, with Poland's Filmweb sweep and
   *  nearby towns) are filed under the PAGE their cinema is on, not the group they
   *  are wired in above: which page lists which venue is data (`models.PolishPages`
   *  and `models.UkPages`, re-clustered by each country's `build_pages.py`), and a
   *  re-cluster must not need a single scraper moved here to take effect. The
   *  data-driven countries (Germany's 447, the US's 1,995, Spain's 240 pages) are
   *  built per city to begin with. */
  private val wiredGroups: Seq[Seq[CinemaScraper]] =
    Seq(poland.scrapers, uk.scrapers) ++ (germanBaseByCity.values ++ usBaseByCity.values ++ spanishBaseByCity.values).toSeq
  private val filed = CinemaScraperCatalog.file(wiredGroups, City.forCinema)

  val byCity: Map[City, Seq[CinemaScraper]] = filed.byCity

  /** Every scraper built here whose cinema no page lists — scraped by nothing, so
   *  `CinemaScraperCoverageSpec` holds it empty rather than letting one vanish. */
  val unplaced: Seq[CinemaScraper] = filed.unplaced

  /** How many scrapers the catalog built, every group counted. */
  private[cinemas] val built: Int = wiredGroups.map(_.size).sum

  /** Every raw scraper across every city, in city order. */
  val all: Seq[CinemaScraper] =
    City.all.flatMap(c => byCity.getOrElse(c, Nil))

  /** US chain venues whose own-site client is the catalogue's primary and that keep
   *  flicks.us as their aggregator FALLBACK — the mirror of the Polish own-site→Filmweb
   *  arrangement. Maps each such cinema to its flicks slug, so `WorkerWiring` can build
   *  the fallback `FlicksClient` on demand. No UK venue is here: flicks.co.uk is retired. */
  val flicksFallbackSlugs: Map[Cinema, ChainFlicksFallback.FlicksFallback] = usFlicksFallback

  /** Each German venue's FALLBACK chain — its sources after the primary, in order
   *  ([[GermanSources]]); absent for a venue with only the one source. */
  val germanFallbackFeeds: Map[Cinema, Seq[GermanFeed]] =
    models.Country.Germany.cities.flatMap(_.cinemas).map(c => c -> germanFeeds(c).drop(1)).filter(_._2.nonEmpty).toMap

  /** The German venues whose primary is an aggregator ([[GermanFeed.aggregator]]) and so a peer of its
   *  fallback chain: its listing no day the chain lists is a gap the fallback covers, not a page. */
  val germanAggregatorPrimaries: Set[Cinema] =
    germanFallbackFeeds.keySet.filter(c => germanFeeds(c).headOption.exists(_.aggregator))

  /** Each SensaCine-listed Spanish venue read off another source — taquilla.com or
   *  Artesiete's own page ([[SpanishOwnSourcesData]]) — by the SensaCine theaterId its
   *  FALLBACK reads ([[sensacineScraper]]): where it was scraped before, and what the
   *  other source had to beat to take it over (`data/spain/taquilla.json`,
   *  `data/spain/artesiete.json`). */
  val spanishSensacineFallback: Map[Cinema, WebediaTheaterId] =
    models.Country.Spain.cities.flatMap(_.cinemas)
      .flatMap(c => models.SpanishRoster.theaterIdByCinema.get(c)
        .filter(SpanishOwnSourcesData.ownSourced).map(c -> _))
      .toMap

  /** Where every kinoprogramm.com fallback reads its films' catalogue pages: one page per
   *  FILM, the same for every venue showing it, so one cache serves them all. Without it a
   *  whole-Filmstarts outage would fetch every listed film's page at each of 1,500 venues,
   *  where the cache asks each film once per sweep. The TTL stays under the 6h
   *  `DetailEnrich` window every chain cache keeps to, and outlasts one outage sweep. */
  lazy val kinoprogrammFilmTtl: FiniteDuration = 5.hours
  // Lazy, both: the German venues built above may already read them (a kinoprogramm.com primary).
  lazy val kinoprogrammFilmPages: HttpFetch = chainDetailCache("kinoprogramm", http, kinoprogrammFilmTtl)

  /** Union of every cinema scraper's HTTP hosts. `MonitoringHttpFetch`
   *  suppresses per-host uptime rows for these — each cinema's health is
   *  already tracked under its `displayName` by `UptimeRecordingScraper`, so a
   *  per-host row would be a duplicate landing in the uptime page's "Other"
   *  bucket. Single source of truth: a new cinema's client declares its host
   *  (forced by the abstract `CinemaScraper.scrapeHosts`) and is suppressed
   *  automatically — no hand-kept host list to drift. */
  val scrapeHosts: Set[String] = all.flatMap(_.scrapeHosts).toSet ++
    // A fallback feed is scraped for a venue too, but by no catalogue scraper.
    germanFallbackFeeds.toSeq.flatMap { case (c, feeds) => feeds.flatMap(germanFeedScraper(_, c).scrapeHosts) }.toSet

  /** The hosts of the ticketing platforms' venue pages read through an egress other than direct, each by that
   *  egress ([[PolishScraperCatalog.egressByHost]]). (Odeon's posters have a route of their own: the worker's
   *  `odeonPosterFetch`.) */
  val egressByHost: Map[String, HttpFetch] = poland.egressByHost
}

object CinemaScraperCatalog {
  /** Runs a shared feed's read on the thread that asked: the diagnostic ctor's and the specs' replays. */
  val OnTheAskingThread: java.util.concurrent.Executor = (load: Runnable) => load.run()

  /** [[file]]'s answer: every scraper under the page its cinema is on, and the ones
   *  whose cinema is on no page. */
  final case class Filed(byCity: Map[City, Seq[CinemaScraper]], unplaced: Seq[CinemaScraper])

  /** File `groups` of scrapers under the PAGE each one's cinema is on (`pageOf`) —
   *  whichever group it was wired in — keeping every one: scrapers of one page from
   *  several groups sit side by side, in wiring order, and a scraper whose cinema is
   *  on no page is kept as [[Filed.unplaced]] rather than dropped. */
  def file(groups: Seq[Seq[CinemaScraper]], pageOf: Cinema => Option[City]): Filed = {
    val all = groups.flatten
    val pages = all.map(s => s -> pageOf(s.cinema))
    Filed(pages.collect { case (s, Some(city)) => city -> s }.groupMap(_._1)(_._2), pages.collect { case (s, None) => s })
  }
}
