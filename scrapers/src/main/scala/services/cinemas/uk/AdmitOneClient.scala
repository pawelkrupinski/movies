package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.CinemaScraper
import tools.{HttpFetch, HttpRead}

/**
 * One cinema on the Admit One booking platform, read off its own site: Arc Cinemas, Merlin Cinemas and Movie House
 * venues (`data/uk/roster.json` primaries `admitOnePanels` / `admitOneSchedule`). The venue's page carries every day it
 * has published (to 2027-06 on Arc Rotherham, 2026-12-03), so one request is the venue's whole scrape; the platform
 * has no feed to ask instead ([[AdmitOneLayout]]).
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). The sites answered a
 * direct fetch (2026-12-03), so the client rides the shared direct route; a failure throws, the scrape fails and
 * the venue keeps its last listing.
 */
class AdmitOneClient(
  http:                HttpFetch,
  val url:             String,
  layout:              AdmitOneLayout,
  override val cinema: Cinema,
  now:                 () => Instant
) extends CinemaScraper {

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(url)

  override def sourceUrl: Option[String] = Some(url)

  /** The scrape's one reading of the clock: the day its sessions are cut from. */
  def fetch(): Seq[CinemaMovie] =
    layout.moviesOf(HttpRead.page(http, url), url, cinema, LocalDate.ofInstant(now(), TimeZones.UnitedKingdom))
}
