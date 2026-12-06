package services.identityvenuepages

import services.cinemas.common.{DetailEnricher, PageReaders}
import services.identity.*
import services.identity.measures.Listing
import services.tasks.TaskProducer
import services.venuepages.ReadVenuePageTasks

/** A cut-over country's [[PageWait]]: a listing at a venue with a detail page awaits it while that page has
 *  no answer in venue_pages (`VenuePageIndex`), its page read by a `ReadVenuePage` task. A page that
 *  carries the listing's identity (`defersTmdbResolution`) is awaited until read or gone; a
 *  display-only one only until it has been tried — staging likewise lets a display-only page fail. */
final class VenuePageWait(enrichers: Seq[DetailEnricher], index: VenuePageIndex, queue: TaskProducer,
                          freshness: services.freshness.FreshnessStore, clock: java.time.Clock)
    extends PageWait {
  private val readers = new PageReaders(enrichers)

  private def pageOf(listing: Listing): Option[(DetailEnricher, String)] =
    for { page <- listing.page; enricher <- readers.of(listing.cinema, page) } yield enricher -> page

  /** Has a read of `page` never been tried? */
  private def untried(enricher: DetailEnricher, page: String): Boolean =
    freshness.lastFetchedAt(services.venuepages.EnrichDetailsTasks.pageAttempted(enricher.detailGroup, page)).isEmpty

  def awaiting(listing: Listing): Boolean = pageOf(listing).exists { case (enricher, page) =>
    index.unanswered(enricher, page) && (enricher.defersTmdbResolution || untried(enricher, page))
  }
  override def unattempted(listing: Listing): Boolean = pageOf(listing).exists { case (enricher, page) =>
    index.unanswered(enricher, page) && untried(enricher, page)
  }
  def request(listing: Listing): Unit = pageOf(listing).foreach { case (enricher, page) => ReadVenuePageTasks.enqueue(queue, enricher, page, clock.instant()) }
}
