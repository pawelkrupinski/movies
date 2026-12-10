package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * One cinema on Tapos's own cinema site template (`data/uk/roster.json` primary `taposProgramme`, the venue's origin: Rex
 * Elland, Roxy Ulverston, Picture House Keighley; [[TaposProgrammeParser]]). The site prints a few days a film on its programme
 * pages but sells event cinema and the next releases months ahead, so a venue is its three programme pages (now showing,
 * coming soon, event cinema) and the film page of each film that has screenings on sale, which lists every one of them: 3 + N
 * requests, never one for a day. A coming-soon film with only an expected date has no screening and no request.
 *
 * flicks.co.uk, these venues' only source until now, is retired. A failure throws, the scrape fails and the venue keeps its
 * last listing.
 */
// Kept duplication group (LewesDepotClient | TaposProgrammeClient): the clone is the 5-line constructor header (source, origin, venue,
// clock) that about 48 OriginSiteClient subclasses share; removing it is one data-driven client, a redesign of its own.
class TaposProgrammeClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    Seq("/", "/coming-soon", "/event-cinema").flatMap(path => TaposProgrammeParser.cards(page(path), base))
      .filter(_.hasScreenings).distinctBy(_.url)
      .flatMap(card => TaposProgrammeParser.film(HttpRead.page(http, card.url), card.url, cinema, today))
}
