package services.cinemas.us

import java.time.{LocalDate, ZoneId}

import models.Cinema
import services.cinemas.common.CinemaScraper
import tools.HttpFetch

/**
 * The US independents whose OWN site is the scrape primary, keyed by the roster
 * display name (`Cinema.displayName`) — the same key `UsChainVenues` uses, for the
 * same reason: a US venue is built at runtime from `data/us/venues.json`, so there is
 * no case object to name.
 *
 * Unlike the chain venues these keep NO flicks.us fallback. A venue lands here because
 * Flicks stopped listing it: ACME Screening Room's and Acme Theatre Riverton's Flicks
 * pages have answered 404 since 2026-08-31 while both cinemas kept selling (October
 * 2026), and the closure sweep, reading that 404, retired them. A fallback that can
 * only 404 would corroborate the next false closure rather than prevent it — with none,
 * the sweep judges the venue on its own site alone, and over the longer uncorroborated
 * spell.
 *
 * Or because Flicks lists ANOTHER venue's programme under its name (CopiedFeedDetector's
 * DuplicateVenueListing): a fallback reading that page would bring the copy straight back.
 */
object UsIndependentVenues {

  /** A venue whose programme is a Squarespace events collection — see
   *  [[SquarespaceEventsClient]]. Its zone comes from the roster (`VenueClock.zoneOf`),
   *  not from here, so the two cannot disagree. */
  final case class SquarespaceVenue(siteUrl: String, eventsPath: String)

  val squarespace: Map[String, SquarespaceVenue] = Map(
    "ACME Screening Room Lambertville" -> SquarespaceVenue("https://www.acmescreeningroom.org", "/now-playing"),
  )

  /** A venue whose site runs on CinemaPlus — see [[CinemaPlusClient]]. Barry Cinemas
   *  runs two more on the same site (Gem Theatre Riverton, Grand Theatre Lander); Flicks
   *  still lists both, to the same furthest day as barrycinemas.com (2026-10-12), so
   *  they stay on Flicks. */
  final case class CinemaPlusVenue(siteUrl: String, venuePath: String)

  val cinemaPlus: Map[String, CinemaPlusVenue] = Map(
    "Acme Theatre Riverton" -> CinemaPlusVenue("https://barrycinemas.com", "/acme-theater-riverton"),
  )

  /** A Mitchell Theatres house, by its own site's origin — see [[MitchellTheatresClient]].
   *  Southgate Cinema 6's flicks.us page lists Sequoyah Cinema 9's sessions (Garden City,
   *  booked on tickets.sequoyah9.com) since 2026-11-16, and Oasis Cinema 9's lists Chisholm
   *  Trail 8's (Newton, KS, booked on tickets.chisholmtrail8.com) since 2026-12-09; Sequoyah and
   *  Chisholm Trail themselves, and the circuit's other houses, stay on Flicks, which lists them right. */
  val mitchellTheatres: Map[String, String] = Map(
    "Southgate Cinema 6 Liberal" -> "https://www.southgate6.com",
    "Oasis Cinema 9 Nogales"     -> "https://www.oasiscinema9.com",
  )

  /** The own-site scraper for `cinema`, when it is one of these — its zone and `today` the
   *  catalogue's, so the venue's clock stays one place's answer. */
  def scraperFor(http: HttpFetch, cinema: Cinema, zone: ZoneId, today: => LocalDate): Option[CinemaScraper] = {
    val name = cinema.displayName
    squarespace.get(name).map[CinemaScraper](venue =>
      new SquarespaceEventsClient(http, venue.siteUrl, venue.eventsPath, cinema, zone, today = today))
      .orElse(cinemaPlus.get(name).map(venue => new CinemaPlusClient(http, venue.siteUrl, venue.venuePath, cinema, today = today)))
      .orElse(mitchellTheatres.get(name).map(siteUrl => new MitchellTheatresClient(http, siteUrl, cinema, today = today)))
  }

  /** Every display name served by an independent's own site — off the flicks.us sweep. */
  val all: Set[String] = squarespace.keySet ++ cinemaPlus.keySet ++ mitchellTheatres.keySet
}
