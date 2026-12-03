package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import play.api.libs.json.JsValue
import services.cinemas.common.CinemaScraper
import tools.{HttpFetch, HttpRead}

/**
 * One cinema of the Glitterfish cinema-site platform, read off its own site: The Light Cinemas and Parkway Cinemas
 * venues (`data/uk/roster.json` primary `glitterfish`, the venue site's origin). The site's miniguide script carries a
 * rolling window of the venue's days (The Light a fortnight, Parkway a week, 2026-12-03: it adds the next days on
 * Mondays) -- but the venue sells screenings (event cinema, the Christmas programme) months beyond it, so the miniguide
 * is read first and the site's own listings of what it sells later are read after it ([[GlitterfishListingParser]]):
 *
 *  - Parkway: `/film/` and `/film/coming-soon/` print every date of each film they list: 3 requests a venue.
 *  - The Light: `/cinema/comingsoon` prints every date of the films with later screenings, but leaves out some that
 *    have one (a Christmas film with a showing on the 24th), so the film's page, which lists every date it has, is read
 *    for each miniguide film the listing does not name: 2 requests and a page per such film.
 *
 * Never a request per day: the platform answers for one venue at a time and no day is asked for alone.
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). The sites answered a
 * direct fetch (2026-12-03), so the client rides the shared direct route; a failure throws, the scrape fails and the
 * venue keeps its last listing.
 */
class GlitterfishGuideClient(
  http:                HttpFetch,
  origin:              String,
  override val cinema: Cinema,
  now:                 () => Instant
) extends CinemaScraper {

  private val base = origin.stripSuffix("/")

  /** The script the venue's own site loads its film guide from. */
  val guideUrl: String = s"$base/resource/services/miniguide/data.ashx"

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(base)

  override def sourceUrl: Option[String] = Some(base + "/")

  /** The scrape's one reading of the clock: the day its sessions are cut from. */
  def fetch(): Seq[CinemaMovie] = {
    val today = LocalDate.ofInstant(now(), TimeZones.UnitedKingdom)
    val guide = GlitterfishGuideParser.miniguideFilms(HttpRead.page(http, guideUrl), base)
    GlitterfishGuideParser.parse(guide ++ listedBeyond(guide), base, cinema, today)
  }

  /** The films the site's listings add to the miniguide's, with every date they have. */
  private def listedBeyond(guide: Seq[JsValue]): Seq[JsValue] =
    if (base.contains(ParkwayHost)) Seq("/film/", "/film/coming-soon/").flatMap(path => GlitterfishListingParser.parkwayFilms(page(path)))
    else {
      val listed = GlitterfishListingParser.lightFilms(page("/cinema/comingsoon"))
      val named  = listed.flatMap(film => urlOf(film)).toSet
      listed ++ guide.filterNot(film => urlOf(film).exists(named)).flatMap(film => urlOf(film).map(path => GlitterfishListingParser.withPageDates(film, page(path))))
    }

  private def page(path: String): String = HttpRead.page(http, base + path)

  private def urlOf(film: JsValue): Option[String] = (film \ "Url").asOpt[String].filter(_.nonEmpty)

  private val ParkwayHost = "parkwaycinemas.co.uk"
}
