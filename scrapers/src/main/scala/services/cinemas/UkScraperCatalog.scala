package services.cinemas

import java.time.LocalDate

import models.*
import services.cinemas.common.{CinemaScraper, DetailEnricher, FlicksClient, GatsbyBoxOfficeClient, RetiredSourceScraper, SourceRetired, VueCinemasPlatformClient}
import services.cinemas.uk.{AdmitOneClient, BfiSouthbankClient, CineworldClient, GlitterfishGuideClient, NovaCinemaClient, OdeonClient, PicturehouseClient, PicturehouseSchedule, OmniplexClient, QuadDerbyClient, ReelJacroClient, SavoyClient, SpektrixClient, TheOldCourtClient, TicketsolveClient, UkFeed, UkSourcesData, UkVenueSources}

/**
 * Every UK venue's scraper, as [[CinemaScraperCatalog]] files them: the chains' own sites and the
 * independents' box offices. Which source each venue has is data (`data/uk/roster.json`, generated into
 * [[UkSourcesData]]); the page a venue is listed on is `models.UkPages`.
 *
 * flicks.co.uk IS RETIRED as a scrape source (the owner, 2026-12-03, deciding Record scrape fixtures #226/#227:
 * "Retire Flicks for scraping in the UK", "retire flicks but keep the cinemas data"): from 2026-12-02 ~15:25Z it
 * answered every page 403, directly and through the residential proxy. A venue it was the only source of
 * ([[UkFeed.Flicks]]) is a [[RetiredSourceScraper]] over its Flicks client (`flicks`, built by the catalog): never
 * scraped, its stored listing and its films' details kept, until it gets an own-site client. No own-site venue
 * falls back to Flicks.
 */
final class UkScraperCatalog(egress: CinemaEgress, venueClock: VenueClock, flicks: (String, Cinema) => FlicksClient) {
  private val http           = egress.direct
  private val flicksFetch    = egress.flicks
  private val vueFetch       = egress.vue
  private val odeonFetch     = egress.odeon
  private val odeonBearer    = egress.odeonBearer
  /** Picturehouse's one chain-wide schedule, fetched once for all its venues. */
  private val picturehouse   = new PicturehouseSchedule(http)

  /** Today in the UK, asked afresh at every read. */
  private def today: LocalDate = venueClock.today(TimeZones.UnitedKingdom)

  /** Every UK venue's scraper, in roster.json's order — its groups' order is each page's scrape
   *  order, so moving a group reorders the scrapers of every page it shares. */
  val scrapers: Seq[CinemaScraper] = UkSourcesData.venues.map(scraper)

  /** The Flicks client of each venue that moved off flicks.co.uk to a source reading no page of its own (a box office, a
   *  chain's own site): the reader of the Flicks film pages the listings it still holds name, whose year and directors
   *  identity decides on — those pages stay read, as a retired venue's do ([[RetiredSourceScraper]]), until the listings
   *  naming them pass. It reads Flicks' film pages only ([[FlicksClient.reads]]), and is never scraped. */
  val keptPageReaders: Seq[DetailEnricher] = UkSourcesData.venues.zip(scrapers).collect {
    case (UkVenueSources(cinema, primary, Some(slug)), own) if !primary.isInstanceOf[UkFeed.Flicks] && !own.isInstanceOf[DetailEnricher] =>
      flicks(slug, cinema)
  }

  private def scraper(venue: UkVenueSources): CinemaScraper = venue.primary match {
    case UkFeed.Flicks(slug)         => RetiredSourceScraper.of(flicks(slug, venue.cinema), UkScraperCatalog.FlicksRetired)
    case chain: UkFeed.Chain         => chainScraper(chain, venue.cinema)
    case boxOffice: UkFeed.BoxOffice => boxOfficeScraper(boxOffice, venue.cinema)
  }

  // UK chain own-site clients, each venue's only source. Cineworld + Vue are Cloudflare-403'd from our
  // Fly datacenter IP (verified in prod 2026-07-27), so they egress residential:
  // Cineworld via `flicksFetch` (GET-only, per-venue sticky is fine), Vue via
  // `vueFetch` (host-sticky, for its token cookie), Odeon via `odeonFetch`.
  // Showcase/Everyman still reach the origin directly, so they use `http`.
  private def chainScraper(feed: UkFeed.Chain, cinema: Cinema): CinemaScraper = feed match {
    case UkFeed.Cineworld(slug) => new CineworldClient(flicksFetch, CineworldClient.listing(flicksFetch, slug, cinema, today))
    case UkFeed.Vue(id) => new VueCinemasPlatformClient(vueFetch, VueCinemasPlatformClient.MyVueBaseUrl, id, cinema)
    case UkFeed.Showcase(id) =>
      new GatsbyBoxOfficeClient(http, GatsbyBoxOfficeClient.ShowcaseBaseUrl, id, cinema, today = today)
    case UkFeed.Everyman(id) =>
      new GatsbyBoxOfficeClient(http, GatsbyBoxOfficeClient.EverymanBaseUrl, id, cinema, today = today)
    // Odeon pulls Vista `ocapi` over the injected JWT (harvested via Zyte); only the
    // token harvest needs a browser, the data fetch needs only the bearer. The ocapi
    // host DOES sit behind Cloudflare though — it answered our Fly IP but 403s the
    // Hetzner egress the worker moved to on 2026-08-29 — so the data fetch goes over
    // the residential `odeonFetch`, not direct `http`. A missing token, or a proxy
    // that can't get through either, throws: the scrape fails and the venue keeps its last listing.
    case UkFeed.Odeon(id) => new OdeonClient(odeonFetch, id, cinema, odeonBearer, today = today)
    // Picturehouse's own endpoint answered a direct fetch (2026-12-03), so it rides `http`; a challenge on our
    // egress throws: the scrape fails and the venue keeps its last listing.
    case UkFeed.Picturehouse(id) => new PicturehouseClient(picturehouse, id, cinema, () => venueClock.instant)
  }

  // A venue's own cinema site answers a direct fetch (2026-12-03). Glitterfish's miniguide script is the venue's whole
  // scrape with a few listing pages beside it; a Reel Jacro site is read from its what's-on, coming-soon and film pages; an Omniplex venue from its calendar's days.
  private def originScraper(site: UkFeed.OriginSite, cinema: Cinema): CinemaScraper = site match {
    case UkFeed.Glitterfish(origin) => new GlitterfishGuideClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.ReelJacro(origin)   => new ReelJacroClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.Omniplex(origin)    => new OmniplexClient(http, origin, cinema, () => venueClock.instant)
  }

  // UK independents read off their own box office (Savoy Systems, Spektrix, Ticketsolve — and
  // the single-venue clients below). Every one of these origins answers our egress directly.
  private def boxOfficeScraper(feed: UkFeed.BoxOffice, cinema: Cinema): CinemaScraper = feed match {
    // An Admit One venue site answers a direct fetch (2026-12-03): its one page is the venue's whole scrape.
    case site: UkFeed.AdmitOne => new AdmitOneClient(http, site.url, site.layout, cinema, () => venueClock.instant)
    case site: UkFeed.OriginSite => originScraper(site, cinema)
    case host: UkFeed.SavoyHost => new SavoyClient(http, host.dllBase, cinema, today = today, host.listing)
    case UkFeed.Spektrix(client, building) => new SpektrixClient(http, client, cinema, today = today, building)
    case UkFeed.Ticketsolve(client) => new TicketsolveClient(http, client, cinema, today = today)
    case UkFeed.QuadDerby => new QuadDerbyClient(http, today = today) // built for Derby QUAD, which it names itself
    case UkFeed.BfiSouthbank => new BfiSouthbankClient(http, cinema, today)
    case UkFeed.NovaCinema => new NovaCinemaClient(http, cinema, today)
    case UkFeed.TheOldCourt => new TheOldCourtClient(http, cinema, today)
  }
}

object UkScraperCatalog {
  /** Why no UK venue is scraped off flicks.co.uk. */
  def FlicksRetired: SourceRetired =
    new SourceRetired("flicks.co.uk", "it has answered 403 to every route since 2026-12-02 (the owner retired it, 2026-12-03)")
}
