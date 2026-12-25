package clients

import services.cinemas.{CinemaEgress, CinemaScraperCatalog}
import _root_.tools.CachingDetailFetch
import services.movies.SingleCountryNormalizer.titleNormalizer

import java.time.LocalDate
import java.util.concurrent.ForkJoinPool

/** The production scraper catalogue over `egress` as of `today`: every background load on the asking thread, and no listing
 *  kept from an earlier scrape. */
object CatalogueOver {
  def apply(egress: CinemaEgress, today: LocalDate): CinemaScraperCatalog =
    new CinemaScraperCatalog(egress, venueClock = models.VenueClock.fixedOn(today),
      chainDetailCache = (_, fetch, kept) => new CachingDetailFetch(fetch, kept, maintenance = ForkJoinPool.commonPool()), titles = titleNormalizer,
      lastListing = _ => scala.util.Success(Nil), backgroundLoads = CinemaScraperCatalog.OnTheAskingThread)
}
