package services.identityvenuepages

import services.lookupfill.LookupGap
import services.cinemas.common.{DelegatingPageReader, FilmDetail, PageReader}

/**
 * A page reader as the identity model reads it: from venue_pages ([[VenuePageIndex]]), never fetched here. Everything
 * but the fetch is the wrapped reader's. A page not read yet is a gap — `Answer.Unknown` to the model, which re-asks it
 * when the read is announced — never a failure and never a live fetch.
 */
final class IndexedPageReader(protected val reader: PageReader, index: VenuePageIndex) extends DelegatingPageReader {
  override def fetchFilmDetail(ref: String): Option[FilmDetail] =
    index.answer(reader, ref).getOrElse(throw new LookupGap(VenuePageIndex.keyOf(detailGroup, ref)))
}
