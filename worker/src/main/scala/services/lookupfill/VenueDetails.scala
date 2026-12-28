package services.lookupfill

import tools.Spaces.trimmed
import services.cinemas.common.{PageReader, PageReaders}
import services.identity.VenuePages
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, DetailFacts, ObservationReads, Question}
import tools.LookupQuery

/** A listing's venue detail through the reader of its page ([[PageReaders]]): the page's facts as the model reads them.
 *  Each read is the listing's page question's, its venue-detail key named to `reads` (a filing of the page under it
 *  wakes the question). As the model's lookups ([[services.identity.VenuePageLookups]]) every TMDB and IMDb question is
 *  unknown: those are the store's ([[StoredTmdbLookups]], whose `details` these are). */
final class VenueDetails(pageReaders: Seq[PageReader], gaps: TmdbIdentityLookups.Gaps,
                         reads: ObservationReads = ObservationReads.Untracked) extends VenuePages {
  private val readers = new PageReaders(pageReaders)
  private def readerOf(listing: Listing): Option[(PageReader, String)] =
    listing.page.flatMap(page => readers.of(listing.cinema, page).map(_ -> page))

  def hasDetail(listing: Listing): Boolean = readerOf(listing).isDefined

  def detail(listing: Listing): Answer[Option[DetailFacts]] =
    readerOf(listing).fold[Answer[Option[DetailFacts]]](Answer.Known(None)) { case (e, page) =>
      named(listing, e, page)
      gaps.answered(e.fetchFilmDetail(page).map(d =>
        DetailFacts(d.releaseYear, d.director.map(_.trimmed).filter(_.nonEmpty), d.runtimeMinutes, d.originalTitle, d.countries, d.synopsis, d.cast)))
    }

  /** The page's venue-detail key named to `reads` as the listing's page question's -- where `reads` keeps pages: an
   *  untracked reader builds neither. */
  private def named(listing: Listing, reader: PageReader, page: String): Unit =
    if reads.keepsPages then reads.reading(Question.VenuePage(listing.key))(LookupQuery.venueDetail(reader.detailGroup, page).key)
}
