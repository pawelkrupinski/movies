package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.FilmDetail
import tools.HttpFetch

/**
 * The Avenue, Belfast, read off its own site (`data/uk/roster.json` primary `avenueBelfast`, `https://www.theavenuecinema.com`): the
 * `/cinemas/belfast` page is the whole programme, every film with every day it shows, its certificate, running time, synopsis,
 * poster, trailer and booking links ([[AvenueBelfastParser]]), so a scrape is one request. The film's own page adds the director and
 * genres; it is read once a film by the detail enrichment ([[fetchFilmDetail]]), not by the scrape.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class AvenueBelfastClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteDetailClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = AvenueBelfastParser.films(page("/cinemas/belfast"), base, cinema, today)

  override val detailGroup: String = s"avenue-belfast|${cinema.displayName}"

  /** `ref` is the listing's `filmUrl`; a ref off the venue's own site has no detail ([[OriginSiteClient.ownSiteDetail]]). */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] = ownSiteDetail(ref)(AvenueBelfastParser.detail)
}
