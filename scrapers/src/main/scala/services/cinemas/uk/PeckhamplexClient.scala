package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.{DetailEnricher, DetailFetchOutcome, FilmDetail}
import tools.HttpFetch

/**
 * Peckhamplex, read off its own site (`data/uk/roster.json` primary `peckhamplex`, `https://www.peckhamplex.london`): its
 * `/api/v1/film/by/dates` answer lists every day with a screening, to 2027-05-11 (2026-12-04), with their sessions, and
 * the home page's cards add the certificate, poster and film page: two requests, never per day ([[PeckhamplexParser]]).
 *
 * The film's own page (`/film/<slug>`, [[PeckhamplexFilmPage]]) adds the synopsis, the people, runtime, genre, trailer and the
 * large poster; it is read once a film by the detail enrichment, not by the scrape.
 *
 * flicks.co.uk, this venue's only source until now, is retired (it answers every route 403). The site answered a direct
 * fetch (2026-12-04); a failure throws, the scrape fails and the venue keeps its last listing.
 */
class PeckhamplexClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) with DetailEnricher {

  protected def films(today: LocalDate): Seq[CinemaMovie] = {
    val sessions = page("/api/v1/film/by/dates")
    PeckhamplexParser.films(sessions, PeckhamplexParser.cards(page("/"), base), cinema, today)
  }

  // ── deferred detail: the film page, which the listing lacks ──

  override val detailGroup: String = s"peckhamplex|${cinema.displayName}"

  /** `ref` is the listing's `filmUrl`; a ref off the venue's own site has no detail ([[DetailFetchOutcome.ownSitePage]]). */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] = DetailFetchOutcome.ownSitePage(http, ref, scrapeHosts)(PeckhamplexFilmPage.parse)
}
