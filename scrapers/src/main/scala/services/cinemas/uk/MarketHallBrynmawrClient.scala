package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.FilmDetail
import tools.HttpFetch

/**
 * The Market Hall Cinema, Brynmawr, read off its own site (`data/uk/roster.json` primary `marketHallBrynmawr`,
 * `https://markethallcinema.co.uk`): the Show Times page is the whole programme the cinema has published (the week, 2026-12-07), every film
 * with every day, screen and note, its running time, certificate and poster ([[MarketHallBrynmawrParser]]), so a scrape is that one request.
 * An event's own page adds the synopsis and trailer; it is read once a film by the detail enrichment ([[fetchFilmDetail]]), not by the scrape.
 * The Coming Soon page has no times to read, so it is not asked.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class MarketHallBrynmawrClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteDetailClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = MarketHallBrynmawrParser.films(page("/show-times"), base, cinema, today)

  override val detailGroup: String = s"market-hall-brynmawr|${cinema.displayName}"

  /** `ref` is the listing's `filmUrl`; a ref off the venue's own site has no detail ([[OriginSiteClient.ownSiteDetail]]). */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] = ownSiteDetail(ref)(MarketHallBrynmawrParser.detail)
}
