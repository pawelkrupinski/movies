package services.cinemas

import java.time.LocalDate

import models.*
import tools.HttpFetch
import services.cinemas.common.{CinemaScraper, FlicksClient, GatsbyBoxOfficeClient, RetiredSourceScraper, SourceRetired, VueCinemasPlatformClient}
import services.cinemas.uk.{SingleVenueClient, CrossHandsHallClient, MareelLerwickClient, FraserCentreClient, HailshamPavilionClient, RegentBlackpoolClient, RoyaltyBownessClient, AvenueBelfastClient, RedCarpetBartonClient, FestivalDraytonClient, AnLanntairStornowayClient, PickaquoyKirkwallClient, VillagePictureHouseCuddingtonClient, MarketHallBrynmawrClient, BroadwayLetchworthClient, TicketTailorClient, CinemaCloudClient, QftBelfastClient, AdmitOneDetailsClient, EventsCalendarCinemaClient, BridlingtonForumClient, HolyheadCinemaClient, WooCommerceCinemaClient, WixEventsCinemaClient, WixEventsCinemaParser, KinoTeatrClient, ChiddingfoldCinemaClient, AdmitOneClient, BfiCinemasClient, BfiProgramme, CapitolHorshamClient, CastleCinemaClient, CinesyncClient, CineworldClient, CurzonClient, CurzonSharedOcapi, DiaryProgrammeClient, ElectricCinemaClient, FullartonClient, GlitterfishGuideClient, ImcCinemasClient, IndyClient, KinoDigitalClient, LeighFilmFactoryClient, NickelLondonClient, NovaCinemaClient, OdeonClient, OmniplexClient, PeckhamplexClient, PicturehouseClient, PicturehouseSchedule, QuadDerbyClient, GwynHallClient, JacroSiteClient, LewesDepotClient, ReelJacroClient, SaffronScreenClient, SavoyClient, ScottCinemasClient, SherborneCinemaClient, SjtScarboroughClient, SpektrixClient, SquarespaceCinemaClient, StamfordArtsClient, TaposProgrammeClient, TheOldCourtClient, TicketsolveClient, UkFeed, UkSourcesData, UkVenueSources, VeeziSessionsClient, VistaChain, VistaOcapi, WtwCinemasClient}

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
final class UkScraperCatalog(egress: CinemaEgress, venueClock: VenueClock, flicks: (String, Cinema) => FlicksClient,
                            picturehouseFilmPages: HttpFetch, glitterfishFilmPages: HttpFetch, scottFilmPages: HttpFetch,
                            cinemaCloudFilmPages: HttpFetch) {
  private val http           = egress.direct
  private val bfiProgramme   = new BfiProgramme(http)
  private val flicksFetch    = egress.flicks
  private val vueFetch       = egress.vue
  private val vistaFetch     = egress.vista
  private val odeonBearer    = egress.odeonBearer
  private val curzonBearer   = egress.curzonBearer
  /** Curzon's one estate-wide ocapi answer a day (and one for its days), shared by every Curzon venue. */
  private val curzon         = new CurzonSharedOcapi(new VistaOcapi(VistaChain.Curzon, vistaFetch, curzonBearer),
    UkSourcesData.venues.collect { case UkVenueSources(_, UkFeed.Curzon(id), _) => id }, () => venueClock.instant)
  /** Picturehouse's one chain-wide schedule, fetched once for all its venues. */
  private val picturehouse   = new PicturehouseSchedule(http)

  /** Today in the UK, asked afresh at every read. */
  private def today: LocalDate = venueClock.today(TimeZones.UnitedKingdom)

  /** Every UK venue's scraper, in roster.json's order — its groups' order is each page's scrape
   *  order, so moving a group reorders the scrapers of every page it shares. */
  val scrapers: Seq[CinemaScraper] = UkSourcesData.venues.map(scraper)

  private def scraper(venue: UkVenueSources): CinemaScraper = venue.primary match {
    case UkFeed.Flicks(slug)         => RetiredSourceScraper.of(flicks(slug, venue.cinema), UkScraperCatalog.FlicksRetired)
    case chain: UkFeed.Chain         => chainScraper(chain, venue.cinema)
    case boxOffice: UkFeed.BoxOffice => boxOfficeScraper(boxOffice, venue.cinema)
  }

  // UK chain own-site clients, each venue's only source. Cineworld + Vue are Cloudflare-403'd from our
  // Fly datacenter IP (verified in prod 2026-07-27), so they egress residential:
  // Cineworld via `flicksFetch` (GET-only, per-venue sticky is fine), Vue via
  // `vueFetch` (host-sticky, for its token cookie), Odeon and Curzon via `vistaFetch`.
  // Showcase/Everyman still reach the origin directly, so they use `http`.
  private def chainScraper(feed: UkFeed.Chain, cinema: Cinema): CinemaScraper = feed match {
    case UkFeed.Cineworld(slug) => new CineworldClient(CineworldClient.listing(flicksFetch, slug, cinema, today))
    case UkFeed.Vue(id) => new VueCinemasPlatformClient(vueFetch, VueCinemasPlatformClient.MyVueBaseUrl, id, cinema)
    case UkFeed.Showcase(id) =>
      new GatsbyBoxOfficeClient(http, GatsbyBoxOfficeClient.ShowcaseBaseUrl, id, cinema, today = today)
    case UkFeed.Everyman(id) =>
      new GatsbyBoxOfficeClient(http, GatsbyBoxOfficeClient.EverymanBaseUrl, id, cinema, today = today)
    // Odeon pulls Vista `ocapi` over the injected JWT (harvested via Zyte); only the
    // token harvest needs a browser, the data fetch needs only the bearer. The ocapi
    // host DOES sit behind Cloudflare though — it answered our Fly IP but 403s the
    // Hetzner egress the worker moved to on 2026-08-29 — so the data fetch goes over
    // the residential `vistaFetch`, not direct `http`. A missing token, or a proxy
    // that can't get through either, throws: the scrape fails and the venue keeps its last listing.
    case UkFeed.Odeon(id) => new OdeonClient(vistaFetch, id, cinema, odeonBearer, today = today)
    // Curzon's Vista ocapi (`digital-api.curzon.com`) is the same API behind the same Cloudflare, with its own token
    // harvested from its own page (one harvester a chain): same route, same failure behaviour.
    case UkFeed.Curzon(id) => new CurzonClient(curzon, id, cinema, today = today)
    // Picturehouse's own endpoint answered a direct fetch (2026-12-03), so it rides `http`; a challenge on our
    // egress throws: the scrape fails and the venue keeps its last listing.
    case UkFeed.Picturehouse(id) => new PicturehouseClient(picturehouse, id, cinema, () => venueClock.instant, picturehouseFilmPages)
  }

  // A venue's own cinema site answers a direct fetch (2026-12-03). Glitterfish's miniguide script is the venue's whole
  // scrape with a few listing pages beside it; a Reel Jacro site is read from its what's-on, coming-soon and film pages; an Omniplex venue from its calendar's days.
  private def originScraper(site: UkFeed.OriginSite, cinema: Cinema): CinemaScraper = site match {
    case UkFeed.Glitterfish(origin) => new GlitterfishGuideClient(http, origin, cinema, () => venueClock.instant, glitterfishFilmPages)
    case own: UkFeed.OwnSite        => ownSiteScraper(own, cinema)
    case UkFeed.ReelJacro(origin)   => new ReelJacroClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.Omniplex(origin)    => new OmniplexClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.Cinesync(origin)    => new CinesyncClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.ScottCinemas(origin) => new ScottCinemasClient(http, origin, cinema, () => venueClock.instant, scottFilmPages)
    case UkFeed.WtwCinemas(origin)  => new WtwCinemasClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.ElectricCinema(cinemaId, origin) => new ElectricCinemaClient(http, cinemaId, origin, cinema, () => venueClock.instant)
    case UkFeed.Indy(siteId, origin) => new IndyClient(http, siteId, origin, cinema, () => venueClock.instant)
  }

  // A venue's (or a small platform's) own site, read by a client of its own.
  private def ownSiteScraper(site: UkFeed.OwnSite, cinema: Cinema): CinemaScraper = site match {
    case UkFeed.GatsbyBoxOffice(origin, theaterId) => GatsbyBoxOfficeClient.independent(http, origin, theaterId, cinema, today)
    case UkFeed.Imc(origin)          => new ImcCinemasClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.KinoDigital(origin)  => new KinoDigitalClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.StamfordArts(origin) => new StamfordArtsClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.CapitolHorsham(origin) => new CapitolHorshamClient(http, origin, cinema, () => venueClock.instant)
    case venue: UkFeed.SingleVenueSite => SingleVenueClient(http, venue, cinema, () => venueClock.instant)
    case pages: UkFeed.FilmPageSite    => filmPageScraper(pages, cinema)
    case html: UkFeed.HtmlSite         => htmlSiteScraper(html, cinema)
    case ticketed: UkFeed.TicketedSite => ticketedSiteScraper(ticketed, cinema)
  }

  // An own site read from one page per film, each listing every screening.
  private def filmPageScraper(site: UkFeed.FilmPageSite, cinema: Cinema): CinemaScraper = site match {
    case UkFeed.JacroSite(origin)      => new JacroSiteClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.TaposProgramme(origin) => new TaposProgrammeClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.GwynHall(origin)       => new GwynHallClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.LewesDepot(origin)     => new LewesDepotClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.HolyheadCinema(origin) => new HolyheadCinemaClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.BridlingtonForum(origin) => new BridlingtonForumClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.EventsCalendarCinema(origin, category) => new EventsCalendarCinemaClient(http, origin, cinema, () => venueClock.instant, category)
    case UkFeed.AdmitOneDetails(origin) => new AdmitOneDetailsClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.VeeziSessions(origin, siteTokens) => new VeeziSessionsClient(http, origin, siteTokens, cinema, () => venueClock.instant)
  }

  // A venue read from a page of its own, one client each.
  private def pageReadScraper(site: UkFeed.PageReadSite, cinema: Cinema): CinemaScraper = site match {
    case UkFeed.TicketTailor(origin) => new TicketTailorClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.HailshamPavilion(origin) => new HailshamPavilionClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.FraserCentre(origin) => new FraserCentreClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.RegentBlackpool(origin) => new RegentBlackpoolClient(http, origin, cinema, () => venueClock.instant)
    case data: UkFeed.OwnDataSite => ownDataScraper(data, cinema)
    case own: UkFeed.OwnPageSite => ownPageScraper(own, cinema)
  }

  // A venue's own site read by a client of its own.
  private def ownPageScraper(site: UkFeed.OwnPageSite, cinema: Cinema): CinemaScraper = site match {
    case UkFeed.RoyaltyBowness(origin) => new RoyaltyBownessClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.AvenueBelfast(origin) => new AvenueBelfastClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.RedCarpetBarton(origin) => new RedCarpetBartonClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.FestivalDrayton(origin) => new FestivalDraytonClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.AnLanntairStornoway(origin) => new AnLanntairStornowayClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.PickaquoyKirkwall(origin) => new PickaquoyKirkwallClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.VillagePictureHouseCuddington(origin) => new VillagePictureHouseCuddingtonClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.MarketHallBrynmawr(origin) => new MarketHallBrynmawrClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.BroadwayLetchworth(origin) => new BroadwayLetchworthClient(http, origin, cinema, () => venueClock.instant)
  }

  // An own site read from the JSON its pages serve or embed.
  private def ownDataScraper(site: UkFeed.OwnDataSite, cinema: Cinema): CinemaScraper = site match {
    case UkFeed.CrossHandsHall(origin) => new CrossHandsHallClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.MareelLerwick(origin) => new MareelLerwickClient(http, origin, cinema, () => venueClock.instant)
  }

  // An own site read from its HTML pages.
  private def htmlSiteScraper(site: UkFeed.HtmlSite, cinema: Cinema): CinemaScraper = site match {
    case UkFeed.SaffronScreen(origin) => new SaffronScreenClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.CastleCinema(origin) => new CastleCinemaClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.SjtScarborough(origin) => new SjtScarboroughClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.Peckhamplex(origin)  => new PeckhamplexClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.WooCommerceCinema(origin) => new WooCommerceCinemaClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.NickelLondon(origin) => new NickelLondonClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.QftBelfast(origin) => new QftBelfastClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.CinemaCloud(origin) => new CinemaCloudClient(http, origin, cinema, () => venueClock.instant, cinemaCloudFilmPages)
    case pages: UkFeed.PageReadSite => pageReadScraper(pages, cinema)
  }

  // An own site of a venue that sells through TicketSource (blocked to us), read off its own pages.
  private def ticketedSiteScraper(site: UkFeed.TicketedSite, cinema: Cinema): CinemaScraper = site match {
    case UkFeed.DiaryProgramme(origin) => new DiaryProgrammeClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.LeighFilmFactory(origin) => new LeighFilmFactoryClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.SherborneCinema(origin) => new SherborneCinemaClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.WixEventsCinema(origin) => new WixEventsCinemaClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.WixMixedEventsCinema(origin) => new WixEventsCinemaClient(http, origin, cinema, () => venueClock.instant, WixEventsCinemaParser.Programme.Mixed)
    case UkFeed.KinoTeatr(origin) => new KinoTeatrClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.ChiddingfoldCinema(origin) => new ChiddingfoldCinemaClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.Fullarton(origin)    => new FullartonClient(http, origin, cinema, () => venueClock.instant)
    case UkFeed.SquarespaceCinema(origin, path) => new SquarespaceCinemaClient(http, origin, path, cinema, () => venueClock.instant)
  }

  // UK independents read off their own box office (Savoy Systems, Spektrix, Ticketsolve — and
  // the single-venue clients below). Every one of these origins answers our egress directly.
  private def boxOfficeScraper(feed: UkFeed.BoxOffice, cinema: Cinema): CinemaScraper = feed match {
    // An Admit One venue site answers a direct fetch (2026-12-03): its one page is the venue's whole scrape.
    case site: UkFeed.AdmitOne => new AdmitOneClient(http, site.url, site.layout, cinema, () => venueClock.instant)
    case site: UkFeed.OriginSite => originScraper(site, cinema)
    case host: UkFeed.SavoyHost => new SavoyClient(http, host.dllBase, cinema, today = today, host.listing)
    case UkFeed.Spektrix(client, building, wholeProgramme) => new SpektrixClient(http, client, cinema, today = today, building, wholeProgramme)
    case UkFeed.Ticketsolve(client, programme) => new TicketsolveClient(http, client, cinema, today = today, programme)
    case UkFeed.QuadDerby => new QuadDerbyClient(http, today = today) // built for Derby QUAD, which it names itself
    case UkFeed.Bfi(site) => new BfiCinemasClient(bfiProgramme, cinema, site, () => venueClock.instant, today)
    case UkFeed.NovaCinema => new NovaCinemaClient(http, cinema, today)
    case UkFeed.TheOldCourt => new TheOldCourtClient(http, cinema, today)
  }
}

object UkScraperCatalog {
  /** Why no UK venue is scraped off flicks.co.uk. */
  def FlicksRetired: SourceRetired =
    new SourceRetired("flicks.co.uk", "it has answered 403 to every route since 2026-12-02 (the owner retired it, 2026-12-03)")
}
