package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.FilmDetail
import tools.HttpFetch

/**
 * The Phoenix Cinema, Kirkwall (Orkney), read off the Pickaquoy Centre's own site (`data/uk/roster.json` primary `pickaquoyKirkwall`,
 * `https://www.pickaquoy.co.uk`): the cinema's What's on page is every film and event with every day it shows, its certificate, poster and
 * booking link ([[PickaquoyKirkwallParser]]), so a scrape is that one request. A film's own page adds the running time, trailer and
 * synopsis; it is read once a film by the detail enrichment ([[fetchFilmDetail]]), not by the scrape. The booking site is a single-page
 * application, kept as the booking link and never fetched.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class PickaquoyKirkwallClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteDetailClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = PickaquoyKirkwallParser.films(page("/cinema/whats-on"), base, cinema, today)

  override val detailGroup: String = s"pickaquoy-kirkwall|${cinema.displayName}"

  /** `ref` is the listing's `filmUrl`; a ref off the venue's own site has no detail ([[OriginSiteClient.ownSiteDetail]]). */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] = ownSiteDetail(ref)(PickaquoyKirkwallParser.detail)
}
