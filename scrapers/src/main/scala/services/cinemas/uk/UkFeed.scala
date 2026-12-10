package services.cinemas.uk

import models.{Cinema, FlicksCinemaSlug}
import services.cinemas.common.{BoxOfficeTheaterId, VueCinemaId}

/** The source a UK venue's programme is scraped from, with the venue's handle in it — a row's
 *  `primary` in `data/uk/roster.json`, generated into [[UkSourcesData]]'s table. `UkScraperCatalog`
 *  builds each venue's scraper from it. */
sealed trait UkFeed {
  /** A chain's own site (Cineworld / Vue / Showcase / Everyman / Odeon / Curzon / Picturehouse: a [[UkFeed.Chain]]), rather than an
   *  independent's box office or flicks.co.uk. */
  def chain: Boolean = false
}

object UkFeed {
  /** A chain's own site, by the chain's handle for the venue. */
  sealed trait Chain extends UkFeed { final override def chain = true }
  /** An independent's own box office: a ticketing system's install, or a client built for the one venue. */
  sealed trait BoxOffice extends UkFeed

  /** flicks.co.uk's page for the venue: its only source, RETIRED 2026-12-03 (flicks.co.uk 403s every route), so the
   *  venue is kept but not scraped (`RetiredSourceScraper`) until it gets an own-site client. */
  final case class Flicks(slug: FlicksCinemaSlug) extends UkFeed
  final case class Cineworld(slug: String) extends Chain
  final case class Vue(id: VueCinemaId) extends Chain
  final case class Showcase(id: BoxOfficeTheaterId) extends Chain
  final case class Everyman(id: BoxOfficeTheaterId) extends Chain
  final case class Odeon(id: VistaSiteId) extends Chain
  /** A Curzon venue, by its Vista ocapi site id (`SOH1`) ([[CurzonClient]]). */
  final case class Curzon(id: VistaSiteId) extends Chain
  /** A Picturehouse cinema, by Vista's cinema id on the chain's one schedule ([[PicturehouseClient]]). */
  final case class Picturehouse(id: PicturehouseCinemaId) extends Chain
  /** An Admit One venue site, by the URL of the page that carries its whole programme, read in the site's `layout`
   *  ([[AdmitOneClient]]). */
  sealed trait AdmitOne extends BoxOffice {
    def url:    String
    def layout: AdmitOneLayout
  }
  /** An Admit One site that prints a panel a day (Arc Cinemas, Movie House). */
  final case class AdmitOnePanels(url: String) extends AdmitOne { def layout: AdmitOneLayout = AdmitOneLayout.Panels }
  /** A Reel Cinemas Admit One site: a what's-on window, the advance-bookings page and the event pages beyond it. */
  final case class AdmitOneAdvance(url: String) extends AdmitOne { def layout: AdmitOneLayout = AdmitOneLayout.WithAdvance }
  /** An Admit One site that prints a full schedule (Merlin Cinemas). */
  final case class AdmitOneSchedule(url: String) extends AdmitOne { def layout: AdmitOneLayout = AdmitOneLayout.FullSchedule }
  /** An Admit One site whose `/whatson/all` page prints a card per film with every day (Dome Worthing, Genesis). */
  final case class AdmitOneAllFilms(url: String) extends AdmitOne { def layout: AdmitOneLayout = AdmitOneLayout.AllFilms }
  /** An Orion Cinemas site (Dereham, Burgess Hill): a panel a day, windows-1252 pages. */
  final case class AdmitOneLatinPanels(url: String) extends AdmitOne { def layout: AdmitOneLayout = AdmitOneLayout.Windows1252Panels }
  /** An Admit One site on the older markup whose `/whatson/all` page is a times table a film (The Mallard). */
  final case class AdmitOneTimes(url: String) extends AdmitOne { def layout: AdmitOneLayout = AdmitOneLayout.TimesTable }
  /** A venue read off its own cinema site, by the site's origin (the venue's base URL). */
  sealed trait OriginSite extends BoxOffice { def origin: String }
  /** An origin site that is one venue's own (or a small platform) with a client of its own, built by `UkScraperCatalog.ownSiteScraper`. */
  sealed trait OwnSite extends OriginSite
  /** An own site read from its HTML pages by a client of its own (Saffron Screen, the Castle, SJT, Peckhamplex, the Nickel, North Bay Playhouse). */
  sealed trait HtmlSite extends OwnSite
  /** A cinema selling each screening as a WooCommerce product, read through its WordPress REST API ([[WooCommerceCinemaClient]]). */
  final case class WooCommerceCinema(origin: String) extends HtmlSite
  /** An own site that sells through TicketSource, which is blocked to us: its pages are the programme and the booking links stay TicketSource's. */
  sealed trait TicketedSite extends OwnSite
  /** An own site read from one page per film, each listing every screening (East Coast, Strand, the Avenue, Rex, Roxy, Keighley, Gwyn Hall, the Depot). */
  sealed trait FilmPageSite extends OwnSite
  /** A Glitterfish cinema site (The Light Cinemas, Parkway Cinemas) ([[GlitterfishGuideClient]]). */
  final case class Glitterfish(origin: String) extends OriginSite
  /** An IMC Cinemas venue's full-schedule page on the chain's site (`imc.ie/Schedule/<Town>/`) ([[ImcCinemasClient]]). */
  final case class Imc(origin: String) extends OwnSite
  /** A Kino Digital venue's page (`kinodigital.co.uk/<town>`), read off the API behind it ([[KinoDigitalClient]]). */
  final case class KinoDigital(origin: String) extends OwnSite
  /** Peckhamplex's own site ([[PeckhamplexClient]]). */
  final case class Peckhamplex(origin: String) extends HtmlSite
  /** The Nickel's own site, Clerkenwell ([[NickelLondonClient]]). */
  final case class NickelLondon(origin: String) extends HtmlSite
  /** StamfordArts's own site ([[StamfordArtsClient]]). */
  final case class StamfordArts(origin: String) extends OwnSite
  /** CapitolHorsham's own site ([[CapitolHorshamClient]]). */
  final case class CapitolHorsham(origin: String) extends OwnSite
  /** SaffronScreen's own site ([[SaffronScreenClient]]). */
  final case class SaffronScreen(origin: String) extends HtmlSite
  /** CastleCinema's own site ([[CastleCinemaClient]]). */
  final case class CastleCinema(origin: String) extends HtmlSite
  /** SjtScarborough's own site ([[SjtScarboroughClient]]). */
  final case class SjtScarborough(origin: String) extends HtmlSite
  /** A venue on the Diary programme software (Star and Shadow Newcastle, the Cube Bristol): its film view of the programme and each event's page ([[DiaryProgrammeClient]]). */
  final case class DiaryProgramme(origin: String) extends TicketedSite
  /** The Fullarton, Castle Douglas: its home page is the programme ([[FullartonClient]]). */
  final case class Fullarton(origin: String) extends TicketedSite
  /** A cinema whose programme is a Squarespace events collection, by the site's origin and the collection's path ([[SquarespaceCinemaClient]]). */
  final case class SquarespaceCinema(origin: String, path: String) extends TicketedSite
  /** A cinema on a Wix site whose programme is its Wix Events list ([[WixEventsCinemaClient]]). */
  final case class WixEventsCinema(origin: String) extends TicketedSite
  /** A hall on a Wix site whose Wix Events list holds films among other events, each sold on its event's page (the New Vic, Tisbury) ([[WixEventsCinemaClient]]). */
  final case class WixMixedEventsCinema(origin: String) extends TicketedSite
  /** Kino-Teatr, St Leonards: its day-to-day page, a card for each event with a film's facts line, synopsis and days ([[KinoTeatrClient]]). */
  final case class KinoTeatr(origin: String) extends TicketedSite
  /** Chiddingfold Village Hall Cinema: its home page's film cards and each film's Wix event page ([[ChiddingfoldCinemaClient]]). */
  final case class ChiddingfoldCinema(origin: String) extends TicketedSite
  /** Leigh Film Factory's own site ([[LeighFilmFactoryClient]]). */
  final case class LeighFilmFactory(origin: String) extends TicketedSite
  /** The Sherborne Cinema's own site ([[SherborneCinemaClient]]). */
  final case class SherborneCinema(origin: String) extends TicketedSite
  /** A Reel Cinemas Jacro site (`reelcinemas.co.uk/<town>`) ([[ReelJacroClient]]). */
  final case class ReelJacro(origin: String) extends OriginSite
  /** A cinema on its own Jacro-plugin site (East Coast Cinema, Strand Belfast, The Avenue Minehead): the plugin's full schedule and each film's page ([[JacroSiteClient]]). */
  final case class JacroSite(origin: String) extends FilmPageSite
  /** A venue on Tapos's own cinema site template (Rex Elland, Roxy Ulverston, Picture House Keighley): its programme pages and each film's page ([[TaposProgrammeClient]]). */
  final case class TaposProgramme(origin: String) extends FilmPageSite
  /** Gwyn Hall, Neath: its events plugin's REST list, and each event's page afterwards ([[GwynHallClient]]). */
  final case class GwynHall(origin: String) extends FilmPageSite
  /** The Depot, Lewes: its listings and each film's page ([[LewesDepotClient]]). */
  final case class LewesDepot(origin: String) extends FilmPageSite
  /** The Empire Cinema Holyhead's own site: its listing pages and each film's page ([[HolyheadCinemaClient]]). */
  final case class HolyheadCinema(origin: String) extends FilmPageSite
  /** The Forum Bridlington: its cinema page, the box office's start page and each film's page ([[BridlingtonForumClient]]). */
  final case class BridlingtonForum(origin: String) extends FilmPageSite
  /** A cinema on a WordPress "The Events Calendar" calendar, by the site's origin with its WordPress path, and the event category
   *  holding its films when the calendar is a town's or a theatre's whole one ([[EventsCalendarCinemaClient]]). */
  final case class EventsCalendarCinema(origin: String, category: Option[String] = None) extends FilmPageSite
  /** A venue whose own site only it uses, read by a client of its own ([[SingleVenueClient]]). */
  sealed trait SingleVenueSite extends OwnSite
  /** The Tivoli Theatre, Wimborne: its film category and each event's page ([[TivoliWimborneClient]]). */
  final case class TivoliWimborne(origin: String) extends SingleVenueSite
  /** The Pavilion Cinema, Whitby: its cinema archive and each event's page ([[WhitbyPavilionClient]]). */
  final case class WhitbyPavilion(origin: String) extends SingleVenueSite
  /** The Ultimate Picture Palace, Oxford: its by-date what's-on tab and each show's page ([[UltimatePicturePalaceClient]]). */
  final case class UltimatePicturePalace(origin: String) extends SingleVenueSite
  /** The Northampton Filmhouse: its film listing and each film's page ([[NorthamptonFilmhouseClient]]). */
  final case class NorthamptonFilmhouse(origin: String) extends SingleVenueSite
  /** The Gulbenkian, Canterbury: its what's-on fragment and each film's page ([[GulbenkianClient]]). */
  final case class Gulbenkian(origin: String) extends SingleVenueSite
  /** A venue on the newer Admit One site template: its home page's films and each film's details page ([[AdmitOneDetailsClient]]). */
  final case class AdmitOneDetails(origin: String) extends FilmPageSite
  /** Queen's Film Theatre Belfast's own site: its all-films page and each film's page ([[QftBelfastClient]]). */
  final case class QftBelfast(origin: String) extends HtmlSite
  /** A venue on Veezi's own sessions pages: Veezi's origin and the venue's site tokens, comma-separated ([[VeeziSessionsClient]]). */
  final case class VeeziSessions(origin: String, siteTokens: String) extends FilmPageSite
  /** A CINEsync cinema site (`<venue>.co.uk`): its sitemap and the film pages' JSON-LD ([[CinesyncClient]]). */
  final case class Cinesync(origin: String) extends OriginSite
  /** A Scott Cinemas site (`<town>.scottcinemas.co.uk`): its `/nowshowing` page ([[ScottCinemasClient]]). */
  final case class ScottCinemas(origin: String) extends OriginSite
  /** A CinemaCloud cinema site (Olympic Barnes, the Power Station, Selfridges): its `/whats-on` page ([[CinemaCloudClient]]). */
  final case class CinemaCloud(origin: String) extends HtmlSite
  /** A venue read from a page of its own that fits no other kind: one client each, grouped so the catalogue dispatches them in one place. */
  sealed trait PageReadSite extends HtmlSite
  /** A cinema selling on its own Ticket Tailor organiser page (the IMAX at Glasgow Science Centre), by that page's URL ([[TicketTailorClient]]). */
  final case class TicketTailor(origin: String) extends PageReadSite
  /** The Hailsham Pavilion's own site: its programme pages, each event's page and its Ticket Tailor days ([[HailshamPavilionClient]]). */
  final case class HailshamPavilion(origin: String) extends PageReadSite
  /** The Fraser Centre, Tranent: its films and live events page, TicketSource's links kept ([[FraserCentreClient]]). */
  final case class FraserCentre(origin: String) extends PageReadSite
  /** The Regent, Blackpool: its cinema page, a card a screening, TicketSource's links kept ([[RegentBlackpoolClient]]). */
  final case class RegentBlackpool(origin: String) extends PageReadSite
  /** A venue's own site read by a client of its own, one page or a page a film or day: grouped so each catalogue dispatch stays small. */
  sealed trait OwnPageSite extends PageReadSite
  /** An own site read from the data its pages serve, embed or load: JSON, or a list the page itself asks for and the site answers. */
  sealed trait OwnDataSite extends PageReadSite
  /** The Corn Exchange, King's Lynn: its what's-on list's pages and each event's page ([[KingsLynnCornExchangeClient]]). */
  final case class KingsLynnCornExchange(origin: String) extends OwnDataSite
  /** A cinema selling on a Digitickets portal's film category, by the portal's origin and the category's path with its branch: each film's event page ([[DigiticketsCinemaClient]]). */
  final case class DigiticketsCinema(origin: String, category: String) extends OwnDataSite
  /** A cinema on a Stellar3 box office (Beau Sejour, Guernsey), by the app's origin and its screen's name: the app's one event search ([[Stellar3CinemaClient]]). */
  final case class Stellar3Cinema(origin: String, screen: String) extends OwnDataSite
  /** The Royalty, Bowness-on-Windermere: its films page, a block a film with every day it shows ([[RoyaltyBownessClient]]). */
  final case class RoyaltyBowness(origin: String) extends OwnPageSite
  /** The Avenue, Belfast: its cinema page, every film with every day it shows, and each film's page for the director and genres ([[AvenueBelfastClient]]). */
  final case class AvenueBelfast(origin: String) extends OwnPageSite
  /** The Red Carpet Cinema & Cafe Bar, Barton Marina: its Now Booking page and each film's page ([[RedCarpetBartonClient]]). */
  final case class RedCarpetBarton(origin: String) extends OwnPageSite
  /** The Festival Drayton Centre, Market Drayton: its cinema page and each film's page ([[FestivalDraytonClient]]). */
  final case class FestivalDrayton(origin: String) extends OwnPageSite
  /** An Lanntair, Stornoway (Isle of Lewis): its On Screen category page and each event's page ([[AnLanntairStornowayClient]]). */
  final case class AnLanntairStornoway(origin: String) extends OwnPageSite
  /** The Phoenix Cinema, Kirkwall (the Pickaquoy Centre): its cinema What's on page, and each film's page for the running time, trailer and synopsis ([[PickaquoyKirkwallClient]]). */
  final case class PickaquoyKirkwall(origin: String) extends OwnPageSite
  /** The Village Picture House, Cuddington (Buckinghamshire): its cinema page, an article a film ([[VillagePictureHouseCuddingtonClient]]). */
  final case class VillagePictureHouseCuddington(origin: String) extends OwnPageSite
  /** The Market Hall Cinema, Brynmawr: its Show Times page, and each event's page for the synopsis and trailer ([[MarketHallBrynmawrClient]]). */
  final case class MarketHallBrynmawr(origin: String) extends OwnPageSite
  /** Broadway Cinema & Theatre, Letchworth: its what's-on page and a page for each other day with a screening ([[BroadwayLetchworthClient]]). */
  final case class BroadwayLetchworth(origin: String) extends OwnPageSite
  /** The Cross Hands Hall & Cinema (Carmarthenshire): its Squarespace films shop's JSON, every film and day in one request ([[CrossHandsHallClient]]). */
  final case class CrossHandsHall(origin: String) extends OwnDataSite
  /** A venue's box office on Monad's ticketing software (Mareel, Lerwick; Haslemere Hall), by its origin and the path of its film category: that folder's list and each film's page ([[MonadBoxOfficeClient]]). */
  final case class MonadBoxOffice(origin: String, category: String) extends OwnDataSite
  /** A WTW Cinemas site (`wtwcinemas.co.uk/<town>`): its full schedule from the Jacro plugin's AJAX answer ([[WtwCinemasClient]]). */
  final case class WtwCinemas(origin: String) extends OriginSite
  /** An Indy Systems venue, by its site id on the platform's API and its own site's origin ([[IndyClient]]). */
  final case class Indy(siteId: IndySiteId, origin: String) extends OriginSite

  /** An Electric Cinema venue, by its cinema id in the chain's one data file and its site's origin ([[ElectricCinemaClient]]). */
  final case class ElectricCinema(cinemaId: ElectricCinemaId, origin: String) extends OriginSite
  /** An Omniplex cinema's page on the chain's own site (`omniplexcinemas.co.uk/cinema/showtimes/<venue>`) ([[OmniplexClient]]). */
  final case class Omniplex(origin: String) extends OriginSite
  /** A Savoy Systems box office, by its dll base, read from the `listing` page ([[SavoyClient]]). */
  sealed trait SavoyHost extends BoxOffice {
    def dllBase: String
    def listing: SavoyClient.Listing
  }
  /** A Savoy Systems box office on the venue's own site. */
  final case class Savoy(dllBase: String) extends SavoyHost { def listing: SavoyClient.Listing = SavoyClient.WhatsOn }
  /** A booking-only Savoy host: the venue's site is elsewhere, Savoy only sells its tickets. */
  final case class SavoyBoxOffice(dllBase: String) extends SavoyHost { def listing: SavoyClient.Listing = SavoyClient.BoxOffice }
  /** A Spektrix client; `building` names the venue's, for a client that sells several; `programme` for one that sells one
   *  cinema and nothing else ([[SpektrixClient.Programme.EveryEventAFilm]]), where every event is a film. */
  final case class Spektrix(client: String, building: Option[String], programme: SpektrixClient.Programme = SpektrixClient.Programme.FilmsAmongOthers) extends BoxOffice
  /** A Ticketsolve client, and which of its shows are films: its own filing or a seating layout's. */
  final case class Ticketsolve(client: String, programme: TicketsolveClient.Programme = TicketsolveClient.Programme.Filed) extends BoxOffice
  /** An independent cinema on Webedia's Gatsby box office (the platform Cineworld, Showcase and Everyman run on), by its own host and the
   *  platform's venue id ([[services.cinemas.common.GatsbyBoxOfficeClient]]). */
  final case class GatsbyBoxOffice(origin: String, theaterId: BoxOfficeTheaterId) extends OwnSite
  /** Derby QUAD's Spektrix with its own detail pages ([[QuadDerbyClient]], built for that one venue). */
  case object QuadDerby extends BoxOffice
  /** One of the BFI's two London venues on its cinemas site ([[BfiCinemasClient]]). */
  final case class Bfi(site: BfiCinemasClient.Site) extends BoxOffice
  case object NovaCinema extends BoxOffice
  /** The Old Court, Windsor: on no Flicks page, scraped off its own site. */
  case object TheOldCourt extends BoxOffice

  /** The feed a generated row names: its kind, as roster.json spells it (`data/uk/scripts/uk_roster.py`'s
   *  `PRIMARY_ARGS`, plus `flicks` for a venue scraped off Flicks), and its arguments. An unknown kind, or
   *  arguments the kind does not take, fails loudly. */
  def parse(kind: String, args: Seq[String]): UkFeed = (args match {
    case Seq()                                    => NoArgument.get(kind)
    case Seq(argument)                            => OneArgument.get(kind).map(_(argument))
    case Seq(first, second)                       => TwoArguments.get(kind).map(_(first, second))
    case _                                        => None
  }).getOrElse(throw new IllegalArgumentException(s"no UK feed $kind(${args.mkString(", ")})"))

  /** The one-argument kinds of a venue read off its own site. */
  private val OwnSiteKinds: Map[String, String => UkFeed] = Map(
    "glitterfish"    -> (Glitterfish(_)),
    "reelJacro"      -> (ReelJacro(_)),
    "jacroSite"      -> (JacroSite(_)),
    "taposProgramme" -> (TaposProgramme(_)),
    "gwynHall"       -> (GwynHall(_)),
    "lewesDepot"     -> (LewesDepot(_)),
    "holyheadCinema" -> (HolyheadCinema(_)),
    "bridlingtonForum" -> (BridlingtonForum(_)),
    "eventsCalendarCinema" -> (EventsCalendarCinema(_, None)),
    "tivoliWimborne" -> (TivoliWimborne(_)),
    "whitbyPavilion" -> (WhitbyPavilion(_)),
    "uppCinema" -> (UltimatePicturePalace(_)),
    "northamptonFilmhouse" -> (NorthamptonFilmhouse(_)),
    "gulbenkian" -> (Gulbenkian(_)),
    "admitOneDetails" -> (AdmitOneDetails(_)),
    "qftBelfast" -> (QftBelfast(_)),
    "stamfordArts" -> (StamfordArts(_)),
    "capitolHorsham" -> (CapitolHorsham(_)),
    "saffronScreen" -> (SaffronScreen(_)),
    "castleCinema" -> (CastleCinema(_)),
    "sjtScarborough" -> (SjtScarborough(_)),
    "diaryProgramme"  -> (DiaryProgramme(_)),
    "leighFilmFactory" -> (LeighFilmFactory(_)),
    "fullarton"      -> (Fullarton(_)),
    "wooCommerceCinema" -> (WooCommerceCinema(_)),
    "wixEventsCinema" -> (WixEventsCinema(_)),
    "wixMixedEventsCinema" -> (WixMixedEventsCinema(_)),
    "kinoTeatr" -> (KinoTeatr(_)),
    "chiddingfoldCinema" -> (ChiddingfoldCinema(_)),
    "sherborneCinema" -> (SherborneCinema(_)),
    "peckhamplex"    -> (Peckhamplex(_)),
    "nickelLondon"   -> (NickelLondon(_))
  )

  /** [[parse]]'s kinds that take one argument: the venue's handle on that source. */
  private val OneArgument: Map[String, String => UkFeed] = OwnSiteKinds ++ Map(
    "flicks"         -> ((slug: String) => Flicks(FlicksCinemaSlug(slug))),
    "cineworld"      -> (Cineworld(_)),
    "vue"            -> ((id: String) => Vue(VueCinemaId(id))),
    "showcase"       -> ((id: String) => Showcase(BoxOfficeTheaterId(id))),
    "everyman"       -> ((id: String) => Everyman(BoxOfficeTheaterId(id))),
    "odeon"          -> ((id: String) => Odeon(VistaSiteId(id))),
    "curzon"         -> ((id: String) => Curzon(VistaSiteId(id))),
    "picturehouse"   -> ((id: String) => Picturehouse(PicturehouseCinemaId(id))),
    "admitOnePanels"   -> (AdmitOnePanels(_)),
    "admitOneSchedule" -> (AdmitOneSchedule(_)),
    "admitOneAdvance"  -> (AdmitOneAdvance(_)),
    "admitOneAllFilms" -> (AdmitOneAllFilms(_)),
    "admitOneLatinPanels" -> (AdmitOneLatinPanels(_)),
    "admitOneTimes"    -> (AdmitOneTimes(_)),
    "kinoDigital"    -> (KinoDigital(_)),
    "imc"            -> (Imc(_)),
    "omniplex"       -> (Omniplex(_)),
    "cinesync"       -> (Cinesync(_)),
    "scottCinemas"   -> (ScottCinemas(_)),
    "cinemaCloud"    -> (CinemaCloud(_)),
    "ticketTailor"   -> (TicketTailor(_)),
    "hailshamPavilion" -> (HailshamPavilion(_)),
    "fraserCentre"   -> (FraserCentre(_)),
    "regentBlackpool" -> (RegentBlackpool(_)),
    "royaltyBowness" -> (RoyaltyBowness(_)),
    "avenueBelfast"  -> (AvenueBelfast(_)),
    "redCarpetBarton" -> (RedCarpetBarton(_)),
    "festivalDrayton" -> (FestivalDrayton(_)),
    "anLanntairStornoway" -> (AnLanntairStornoway(_)),
    "pickaquoyKirkwall" -> (PickaquoyKirkwall(_)),
    "crossHandsHall" -> (CrossHandsHall(_)),
    "kingsLynnCornExchange" -> (KingsLynnCornExchange(_)),
    "villagePictureHouseCuddington" -> (VillagePictureHouseCuddington(_)),
    "marketHallBrynmawr" -> (MarketHallBrynmawr(_)),
    "broadwayLetchworth" -> (BroadwayLetchworth(_)),
    "wtwCinemas"     -> (WtwCinemas(_)),
    "savoy"          -> (Savoy(_)),
    "savoyBoxOffice" -> (SavoyBoxOffice(_)),
    "spektrix"       -> (Spektrix(_, None)),
    "spektrixCinema" -> (Spektrix(_, None, SpektrixClient.Programme.EveryEventAFilm)),
    "ticketsolve"    -> (Ticketsolve(_))
  )

  /** [[parse]]'s kinds that take two: a Spektrix client and its building, an Indy venue's site id and origin. */
  private val TwoArguments: Map[String, (String, String) => UkFeed] = Map(
    "spektrix" -> ((client, building) => Spektrix(client, Some(building))),
    "eventsCalendarCinema" -> ((origin, category) => EventsCalendarCinema(origin, Some(category))),
    "gatsbyBoxOffice" -> ((origin, theater) => GatsbyBoxOffice(origin, BoxOfficeTheaterId(theater))),
    "ticketsolveLayout" -> ((client, layout) => Ticketsolve(client, TicketsolveClient.Programme.InLayout(layout))),
    "indy"     -> ((site, origin) => Indy(IndySiteId(site), origin)),
    "electricCinema" -> ((cinema, origin) => ElectricCinema(ElectricCinemaId(cinema), origin)),
    "squarespaceCinema" -> (SquarespaceCinema(_, _)),
    "monadBoxOffice" -> (MonadBoxOffice(_, _)),
    "digiticketsCinema" -> (DigiticketsCinema(_, _)),
    "stellar3Cinema" -> (Stellar3Cinema(_, _)),
    "veeziSessions" -> (VeeziSessions(_, _))
  )

  /** [[parse]]'s kinds that take none: a client built for one venue. */
  private val NoArgument: Map[String, UkFeed] = Map(
    "quadDerby" -> QuadDerby, "bfiSouthbank" -> Bfi(BfiCinemasClient.Site.Southbank), "bfiImax" -> Bfi(BfiCinemasClient.Site.Imax), "novaCinema" -> NovaCinema, "theOldCourt" -> TheOldCourt)
}

/** One UK venue's sources: its primary, and — for an own-site primary Flicks also lists — its flicks.co.uk
 *  slug, which nothing scrapes since flicks.co.uk was retired (2026-12-03); roster.json keeps it as the venue's
 *  address source (`harvest_towns.py`). */
final case class UkVenueSources(cinema: Cinema, primary: UkFeed, flicksFallback: Option[String])
