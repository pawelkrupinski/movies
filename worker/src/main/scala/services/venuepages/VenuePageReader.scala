package services.venuepages

import java.time.Clock

import services.cinemas.common.{DetailEnricher, DetailFetchOutcome}
import models.VenueDetailRead

/**
 * Reads a venue detail page into `venue_pages`, the one place its facts are written: fetch it, store
 * what it said — its detail, or that it is gone — stamp the page (`pageRead` / `pageGone`, keyed by the
 * page so the answer moves with a listing when rows regroup: [[DetailSchedule.answered]]) and announce it
 * (`VenueDetailRead`), so the identity model re-asks exactly that page. A fetch that failed for now stores
 * nothing: the page keeps whatever it last said, and is asked again on the caller's next tick. So is an
 * answer the store did not take ([[VenuePageRead.unfiled]]): the model reads a page only from the store,
 * and only once its read is announced, so a page read but not filed was not read at all.
 *
 * Every page fetch goes through here — the film rows' enrichment, a cut-over listing's —
 * each caller keeping only what is its own: when a page is due, and what it does with the detail.
 */
final class VenuePageReader(store: VenuePageStore, schedule: DetailSchedule, announce: VenueDetailRead => Unit, clock: Clock) {

  def read(enricher: DetailEnricher, page: String): VenuePageRead = {
    val outcome = enricher.fetchDetail(page)
    val key     = VenuePageKey(enricher.detailGroup, page)
    val now     = clock.instant() // the read's one reading of the time (CLAUDE.md, "Read once")
    val filing  = VenuePage.answered(key, outcome, now).fold[PageFiling](PageFiling.NotFiled)(file(_, now))
    // After the stamps, so a reader of the store sees the answer this announces.
    if filing == PageFiling.Filed then announce(VenueDetailRead(key.detailGroup, page))
    VenuePageRead(outcome, filing, now)
  }

  /** File the answer, and only then schedule on it; whether it was filed. */
  private def file(answer: VenuePage, now: java.time.Instant): PageFiling =
    if store.put(answer) then { schedule.answered(answer, now); PageFiling.Filed } else PageFiling.NotFiled
}

/** Whether `venue_pages` holds the answer a page read came to. */
enum PageFiling derives CanEqual {
  case Filed, NotFiled
}

/** What reading a page did: what the venue answered, whether `venue_pages` holds that answer now, and the moment of
 *  the read (`at`, its one reading of the clock, which the caller's records share). */
final case class VenuePageRead(outcome: DetailFetchOutcome, filing: PageFiling, at: java.time.Instant) {
  /** The venue answered and the store did not take it — a write Mongo applied and never acknowledged within its
   *  wait, on a loaded server. Nothing is stamped or announced, so the caller must ask for the page again: done
   *  with, its film is decided without the page's year and director until the page is next due. */
  def unfiled: Boolean = outcome != DetailFetchOutcome.Failed && filing == PageFiling.NotFiled
}
