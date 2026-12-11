package services.closure

import java.time.Instant

import models.GoneUpstream
import models.{ArchivedScrape, Cinema}
import services.fallback.FallbackState
import services.scrapes.VenueClosure.SourceDrop
import services.scrapes.{ListingCover, VenueClosure}

/** A rostered venue the sweep judges, what covers its listing besides its primary page (a fallback feed corroborates a
 *  source drop; the cover also says who pages its gone page), and the page its primary scrapes (`CinemaScraper.sourceUrl`) — the page whose 404 is the
 *  source-drop evidence, so the one the retirement workflow re-checks. */
final case class ClosureCandidate(cinema: Cinema, cover: ListingCover, page: Option[String] = None) {

  /** Whether the gone-venue alert owns this venue's page-gone spells. */
  def pagedWhenGone: Boolean = cover == ListingCover.PrimaryAlone

  /** The venue's name, as the ledger and the pages know it. */
  def name: String = cinema.displayName

  /** Whether its sources dropped it, by its archived scrape `row` and its fallback's state ([[VenueClosure]]). */
  def dropped(row: ArchivedScrape, fallback: Option[FallbackState], now: Instant): Either[String, SourceDrop] =
    VenueClosure.sourceDropped(row, fallback, cover, cinema.opening, now)

  /** Whether the gone-venue alert has already paged the page-gone spell `row` is in ([[GoneUpstream.pagedAsGone]]). */
  def pagedAsGone(row: ArchivedScrape): Boolean = pagedWhenGone && row.lastBarren.exists(GoneUpstream.pagedAsGone)

  /** Where it sits in a data-driven roster: none for a venue retired by hand. */
  def rosterEntry: Option[RosterEntry] = RosterEntry.of(cinema)
}

object ClosureCandidate {
  /** The venue has a fallback feed. */
  def withFallback(cinema: Cinema, page: Option[String]): ClosureCandidate = ClosureCandidate(cinema, ListingCover.Fallback, page)
  /** The venue has no fallback and only Filmweb lists it. */
  def filmwebOnly(cinema: Cinema, page: Option[String]): ClosureCandidate = ClosureCandidate(cinema, ListingCover.FilmwebOnly, page)
  /** The venue has neither: its primary page alone. */
  def primaryAlone(cinema: Cinema, page: Option[String]): ClosureCandidate = ClosureCandidate(cinema, ListingCover.PrimaryAlone, page)
}
