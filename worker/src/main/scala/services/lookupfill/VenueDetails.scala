package services.lookupfill

import services.cinemas.common.{DetailEnricher, PageReaders}
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, DetailFacts}

/** A listing's venue detail through the enricher that reads its page ([[PageReaders]]): the page's facts as the model
 *  reads them. */
final class VenueDetails(enrichers: Seq[DetailEnricher], gaps: TmdbIdentityLookups.Gaps) {
  private val readers = new PageReaders(enrichers)
  private def readerOf(listing: Listing): Option[(DetailEnricher, String)] =
    listing.page.flatMap(page => readers.of(listing.cinema, page).map(_ -> page))

  def hasDetail(listing: Listing): Boolean = readerOf(listing).isDefined

  def detail(listing: Listing): Answer[Option[DetailFacts]] =
    readerOf(listing).fold[Answer[Option[DetailFacts]]](Answer.Known(None)) { case (e, page) => gaps.answered(e.fetchFilmDetail(page).map(d =>
      DetailFacts(d.releaseYear, d.director.map(_.trim).filter(_.nonEmpty), d.runtimeMinutes, d.originalTitle, d.countries, d.synopsis, d.cast)))
    }
}

