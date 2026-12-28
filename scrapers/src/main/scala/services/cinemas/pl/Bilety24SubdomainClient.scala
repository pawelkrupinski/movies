package services.cinemas.pl

import java.time.LocalDate

import scala.util.Try

import models.*
import services.cinemas.common.{ListingLedger, ListingPages, ScrapeHorizon, SingleSiteScraper}
import services.titles.TitleNormalizer
import tools.{HttpFetch, HttpRead}

/**
 * Client for the LEGACY per-venue bilety24.pl SUBDOMAINS (e.g.
 * `kulturalne-oborniki.bilety24.pl`) that are still alive but whose
 * `/repertuar/` page only renders ONE day at a time: a WordPress
 * `b24-ajax-list` widget lazy-loads each day behind a `?b24_day=YYYY-MM-DD`
 * query param (the day links are plain `<a href="?b24_day=…">`, server-rendered
 * — no JavaScript needed, the param works on a direct GET).
 *
 * This is the counterpart to [[Bilety24OrganizerClient]], which reads the
 * CURRENT main-domain `www.bilety24.pl/kino/organizator/<slug>-<id>` pages that
 * render a venue's whole programme in one shot. The subdomain pages can't be
 * read that way (the base `/repertuar/` only shows the nearest day), so here we
 * walk forward from today for as long as the programme lasts, fetch each
 * `?b24_day=` page, and union the results. These venues screen on scattered days
 * — Kino Astra ran four dates across a month when measured on 2026-08-05, the
 * last of them 25 days out and three weeks past the fixed window this used to
 * ask for — so the walk has to follow the programme, not a guess at its length.
 * See [[ScrapeHorizon.liveDays]]. The per-day HTML carries the SAME
 * `title="Film: <Title> - <YYYY-MM-DD HH:MM> - <city>"` anchor encoding, so we
 * reuse [[Bilety24OrganizerClient.parse]] and merge showtimes by title.
 *
 * One instance per venue (its `repertuarUrl` + `cinema`), so adding another
 * surviving-subdomain venue is a catalog line, not a new client (OCP).
 */
class Bilety24SubdomainClient(
  http:         HttpFetch,
  repertuarUrl: String,
  override val cinema: Cinema,
  today:        => LocalDate,
  titles:       TitleNormalizer
) extends SingleSiteScraper {

  protected def siteUrl: String = repertuarUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val sep = if repertuarUrl.contains("?") then "&" else "?"

    // One `?b24_day=` page per date, read tolerantly: a failed or unparseable day
    // yields no films rather than killing the walk. Each day is fetched once —
    // the walk parses a day to learn whether the programme goes on, so the
    // results are kept rather than asked for twice.
    val byDate = scala.collection.mutable.LinkedHashMap.empty[LocalDate, Try[Seq[CinemaMovie]]]
    val _ = ScrapeHorizon.liveDays(today) { d => // the dates walked: what they hold was gathered on the way
      byDate.getOrElseUpdate(d,
        Try(HttpRead.page(http, s"$repertuarUrl${sep}b24_day=$d")).map(html => Bilety24OrganizerClient.parse(html, cinema, titles)))
        .toOption.exists(_.nonEmpty)
    }
    ListingPages.requireAnyReached(byDate.values)
    acrossDays(byDate.values.toSeq.flatMap(_.toOption))
  }

  /** The days' films merged: the same film recurs on several dates, so each title's showtimes are unioned (deduped,
   *  sorted) into a single row. */
  private def acrossDays(days: Seq[Seq[CinemaMovie]]): Seq[CinemaMovie] =
    days.flatten
      .groupBy(_.movie.title).values.toSeq
      .flatMap { group =>
        val showtimes = group.flatMap(_.showtimes)
          .distinctBy(s => (s.dateTime, s.bookingUrl))
          .sortBy(_.dateTime)
        group.headOption.filter(_ => showtimes.nonEmpty).map(_.copy(showtimes = showtimes))
      }
      .sortBy(_.movie.title)
}
