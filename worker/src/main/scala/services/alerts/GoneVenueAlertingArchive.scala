package services.alerts

import models.GoneUpstream
import models.{BarrenAttempt, Cinema, ScrapeOutcome}
import services.scrapes.{ForwardingScrapeArchive, ScrapeArchiveRepository}

/**
 * The scrape archive, plus one page when a venue with no fallback has answered
 * "page gone" (404/410, [[GoneUpstream.saysPageIsGone]]) on [[GoneUpstream.PagedAfterRuns]]
 * separate scrape runs in a row. Every read and every archiving rule is the wrapped
 * archive's; the run count is its `BarrenAttempt.failedRuns`, so it survives the
 * worker restarts that a 10-hourly venue sees between runs.
 *
 * A venue WITH a fallback is left to `SourceFallbackScraper`, which already pages
 * UNCOVERED when neither side can serve it, and a Filmweb-only venue to
 * `FilmwebDropAlerter`. Only a page-gone answer counts: an
 * aggregator outage (5xx, 403, timeouts) fails every venue it lists at once, and
 * one page per venue would bury the one that means something.
 *
 * Pages on the attempt whose run brings the count onto or over the threshold IN SEASON —
 * not on the retries of that run, which leave it there — so a spell pages once and a
 * later spell (after any run that fetched) can page again, with no state of its own.
 * Off-season runs still count, so a seasonal venue gone since the winter is past the
 * threshold by its season's first run: that run pages, because the attempt before it
 * was off season and paged nothing.
 */
final class GoneVenueAlertingArchive(
  underlying:         ScrapeArchiveRepository,
  // Venues another alert already pages for (a fallback's UNCOVERED, the Filmweb-drop alert).
  pagedElsewhere:     Set[String],
  sendAlert:          String => Unit
) extends ForwardingScrapeArchive(underlying) {
  import GoneVenueAlertingArchive.*

  override protected def storeBarren(cinema: Cinema, city: Option[String], attempt: BarrenAttempt): Unit = {
    val pageOwed = owesPage(cinema, attempt, pagedElsewhere, underlying.find(cinema).flatMap(_.lastBarren))
    // Filed as every forwarding archive files it, so the source's word that it lists no schedule reaches the store.
    super.storeBarren(cinema, city, attempt)
    if pageOwed then
      // reread: read back after our own write rather than re-derive, so the count paged on is the one the archive
      // holds. Neither step can fail the scrape: the Mongo archive's reads and the
      // Telegram send each handle their own failures.
      underlying.find(cinema).flatMap(_.lastBarren).flatMap(messageFor(cinema, _)).foreach(sendAlert)
  }
}

object GoneVenueAlertingArchive {
  /** Whether `attempt` owes the page: a watched venue's attempt that the attempt `before` it did not already page.
   *  `before` is by-name: it is read only for a watched venue's attempt. */
  private[alerts] def owesPage(cinema: Cinema, attempt: BarrenAttempt, pagedElsewhere: Set[String], before: => Option[BarrenAttempt]): Boolean =
    watched(cinema, attempt, pagedElsewhere) && !alreadyPaged(cinema, before)

  /** A failed attempt of a venue no other alert pages for, in its season: a seasonal venue's page going away off its
   *  season is the season ending, not the venue. */
  private[alerts] def watched(cinema: Cinema, attempt: BarrenAttempt, pagedElsewhere: Set[String]): Boolean =
    attempt.outcome == ScrapeOutcome.Failed && !pagedElsewhere(cinema.displayName) && !cinema.opening.offSeasonAt(attempt.at)

  /** The attempt `before` this one already paged: it was in season and its count on the threshold. So only the attempt
   *  that MOVES the count onto the threshold -- or is the first in season to find it there -- pages: the retries of
   *  that run would page again. */
  private[alerts] def alreadyPaged(cinema: Cinema, before: Option[BarrenAttempt]): Boolean =
    before.exists(previous => previous.failedRuns.exists(_ >= GoneUpstream.PagedAfterRuns) && !cinema.opening.offSeasonAt(previous.at))

  private[alerts] def messageFor(cinema: Cinema, barren: BarrenAttempt): Option[String] =
    barren.failedRuns.filter(_ => GoneUpstream.pagedAsGone(barren)).map(runs =>
      s"🚨 ${cinema.displayName} — its page has answered gone on $runs scrape runs in a row " +
      s"(failing since ${barren.runStartedAt}), and no fallback covers it.\n" +
      s"Reason: ${barren.error.getOrElse("")}\n" +
      "That is what a closed venue (or a retired upstream id) looks like — check whether it still exists.")
}
