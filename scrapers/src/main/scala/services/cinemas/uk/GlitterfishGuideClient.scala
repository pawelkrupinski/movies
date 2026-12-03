package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.CinemaScraper
import tools.{HttpFetch, HttpRead}

/**
 * One cinema of the Glitterfish cinema-site platform, read off its own site: The Light Cinemas and Parkway Cinemas
 * venues (`data/uk/roster.json` primary `glitterfish`, the venue site's origin). The site's miniguide script carries
 * every day the venue has published (The Light a fortnight, Parkway a week, 2026-12-03: it adds the next days on
 * Mondays), so one request is the venue's whole scrape ([[GlitterfishGuideParser]]); the platform has no feed that
 * answers for several venues at once.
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
  def fetch(): Seq[CinemaMovie] =
    GlitterfishGuideParser.parse(HttpRead.page(http, guideUrl), base, cinema, LocalDate.ofInstant(now(), TimeZones.UnitedKingdom))
}
