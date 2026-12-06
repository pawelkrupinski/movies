package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.FilmDetail
import tools.HttpFetch

/**
 * One cinema of the CinemaCloud cinema-site template, read off its own site (`data/uk/roster.json` primary `cinemaCloud`, the
 * venue's origin): Olympic Studios Barnes (`olympiccinema.com`), The Cinema in the Power Station (`thecinemainthepowerstation.com`)
 * and The Cinema at Selfridges (`thecinemaatselfridges.com`). A venue's `/whats-on` page prints every day it sells, with every
 * time, so a scrape is ONE request, never one per day ([[CinemaCloudParser]]).
 *
 * The film's own page (`/film/<slug>`, [[CinemaCloudFilmPage]]) adds the year, synopsis, people, countries, genres, trailer and
 * poster the listing lacks; it is read once a film by the detail enrichment, at the venue's own host. The three sites do not print
 * one page between them: a film a site does not show has a page without synopsis or people, and the "Info" text and sound formats
 * are the venue's own.
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). The sites answered a direct fetch
 * with the project's own User-Agent (2026-12-06); a failure throws, the scrape fails and the venue keeps its last listing.
 */
class CinemaCloudClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteDetailClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = CinemaCloudParser.films(page("/whats-on"), base, cinema, today)

  // ── deferred detail: the film page, which the listing lacks ──

  override val detailGroup: String = s"cinemacloud|${cinema.displayName}"

  /** `ref` is the listing's `filmUrl`; a ref off the venue's own site has no detail ([[OriginSiteClient.ownSiteDetail]]). */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] = {
    val thisYear = clock().atZone(TimeZones.UnitedKingdom).getYear
    ownSiteDetail(ref)(CinemaCloudFilmPage.parse(_, thisYear))
  }
}
