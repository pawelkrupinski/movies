package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.FilmDetail
import tools.HttpFetch

/**
 * One cinema of the Castle Cinema platform (Castle Sidcup, Castle Hackney; `data/uk/roster.json` primary `castleCinema`, the
 * venue's origin): its calendar page lists EVERY performance on sale (Sidcup to 2027-05-25, 2026-12-04), so a scrape is ONE
 * request ([[CastleCinemaParser]]), never one per day. A film's page adds its running time, year, people, whole synopsis and
 * trailer and is read once a film by the detail enrichment.
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). A failure throws, the scrape
 * fails and the venue keeps its last listing.
 */
class CastleCinemaClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteDetailClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = CastleCinemaParser.films(page("/calendar/"), base, cinema, today)

  // ── deferred detail: the programme page, which the calendar's tile lacks ──

  override val detailGroup: String = s"castle-cinema|${cinema.displayName}"

  /** `ref` is the listing's `filmUrl`, the programme page; a ref off the venue's own site has no detail ([[OriginSiteClient.ownSiteDetail]]). */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] = ownSiteDetail(ref)(CastleCinemaParser.detail)
}
