package services.tmdb

import services.venuepages.{ForwardingVenuePageStore, VenuePage, VenuePageStore}

/** `inner`, every page whose ANSWER a read moved — its detail, or its being gone — appended to `history` as `venue_pages`
 *  holds it (`answer:venue_pages`, by page id): what a listing's venue detail said at any moment, for a replay. A re-read
 *  stating the same is no entry, its new `readAt` aside — told by the outcome last kept here, never by a read of the
 *  store: a write costs no read for the history (`before` is the outcome kept here, when it is). Bounded: a page
 *  forgotten is kept once more at its next read, no more. */
final class HistoryVenuePageStore(inner: VenuePageStore, history: IdentityHistory, clock: java.time.Clock, build: String)
    extends ForwardingVenuePageStore(inner) {

  private val last: com.github.benmanes.caffeine.cache.Cache[String, VenuePage] =
    tools.BoundedCache.ofSize(HistoryVenuePageStore.PagesHeld).build[String, VenuePage]()

  override def put(page: VenuePage): Boolean = {
    val kept = super.put(page)
    if kept && (history ne IdentityHistory.Discard) then
      VenuePageAnswerEntries.appendMoved(history, Option(last.asMap.put(page.key.id, page)), page, clock.millis(), build)
    kept
  }
}

object HistoryVenuePageStore {
  /** How many pages' last outcomes are remembered to tell a re-read alike. */
  val PagesHeld = 100000
}
