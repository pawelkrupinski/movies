package clients

import services.cinemas.{CinemaEgress, CinemaScraperCatalog}
import _root_.tools.CachingDetailFetch
import services.movies.SingleCountryNormalizer.titleNormalizer

import java.time.LocalDate

/** The production scraper catalogue over `egress` as of `today`: every background load on the asking thread, and no listing
 *  kept from an earlier scrape. */
object CatalogueOver {
  def apply(egress: CinemaEgress, today: LocalDate): CinemaScraperCatalog =
    new CinemaScraperCatalog(egress, venueClock = models.VenueClock.fixedOn(today),
      chainDetailCache = (_, fetch, kept) => new CachingDetailFetch(fetch, kept), titles = titleNormalizer,
      lastListing = _ => scala.util.Success(Nil), backgroundLoads = CinemaScraperCatalog.OnTheAskingThread)
}
