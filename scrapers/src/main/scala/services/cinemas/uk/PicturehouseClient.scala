package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.{CinemaScraper, ListingFeed}

/**
 * One Picturehouse cinema (picturehouses.com), read off the chain's own schedule — the public JSON endpoint behind its
 * site's film lists, which answers for every Picturehouse cinema at once ([[PicturehouseSchedule]] shares the one
 * fetch). `cinemaId` is Vista's zero-padded id for the cinema (`docs/venue-maps/PICTUREHOUSE-VENUE-MAP.tsv`).
 *
 * flicks.co.uk, the venues' only source until now, is retired (it answers every route 403). The site's
 * own endpoint answered a direct fetch (checked 2026-12-03), so the client rides the shared direct route; a failure
 * (a challenge on our egress included) throws, the scrape fails and the venue keeps its last listing.
 */
class PicturehouseClient(
  schedule:            PicturehouseSchedule,
  val cinemaId:        String,
  override val cinema: Cinema,
  now:                 () => Instant
) extends CinemaScraper {

  override def listingFeed: ListingFeed = ListingFeed.Chain

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(PicturehouseClient.Domain)

  // The schedule's cinema ids have no public page of ours to link to; the key is the chain's own venue id.
  override def sourceKey: Option[String] = Some(s"${CinemaScraper.urlKey(PicturehouseClient.Domain)}/cinemas/$cinemaId")

  /** The scrape's one reading of the clock: the schedule's age and the day its sessions are cut from are both its. */
  def fetch(): Seq[CinemaMovie] = {
    val at = now()
    PicturehouseParser.moviesAt(schedule.films(at), cinemaId, cinema, LocalDate.ofInstant(at, TimeZones.UnitedKingdom))
  }
}

object PicturehouseClient {
  val Domain = "https://www.picturehouses.com"
}
