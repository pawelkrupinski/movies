package services.identityvenuepages

import services.cinemas.common.{PageReader, PageReaders}

/**
 * venue_pages as a venue slot is built from it ([[services.movies.VenuePageFacts]]): the index's answer for the listing's
 * page, read by its page's reader ([[PageReaders]]: a market-wide page's whichever venue links it), landed as the detail
 * enrichment lands it on the slot (`FilmDetail.landed`) — never fetched, and only where the read lands on the venue's own
 * slot (a chain's lands on its network source, which no listing builds).
 */
final class IndexedVenuePageFacts(pageReaders: Seq[PageReader], index: VenuePageIndex, enrichmentLanguage: java.util.Locale,
                                  feed: services.identity.agreement.AnswerFeed)
    extends services.movies.VenuePageFacts {
  private val ownSlot = pageReaders.filter(_.landsOnVenueSlot)
  private val readers = new PageReaders(ownSlot)

  /** The venues each group's page may be linked at: a venue reader's own venue; for a market-wide group, any venue a
   *  reader names, its page being the same whichever venue links it. */
  private val cinemasOf: Map[String, Seq[models.Cinema]] = {
    val venues = ownSlot.flatMap(_.ownVenue).distinct
    ownSlot.groupBy(_.detailGroup).view.mapValues(group => if group.exists(_.ownVenue.isEmpty) then venues else group.flatMap(_.ownVenue)).toMap
  }

  def of(cinema: models.Cinema, page: String): Option[models.SourceData] =
    readers.of(cinema, page).flatMap(index.answer(_, page)).flatten.map(_.landed(enrichmentLanguage).pageFields)

  /** The venue pages' filings on the ONE feed every input's change comes on ([[VenuePageIndex]] files there each page
   *  whose answer a settle moved, as the model and the agreement stage read their own): the projection's view of them
   *  (docs/design/identity-no-drift.md, "One dependency index"). */
  private val filings = feed.view(key => Option.when(VenuePageIndex.isKey(key))(key).toList)
  private val takenAt = new java.util.concurrent.atomic.AtomicLong(filings.version)

  /** Each venue page whose answer moved since the last call, as the venue and the page a listing's key names
   *  (`ListingKey.Native`): a slot built from it is built otherwise now, though nothing of its listing moved. None when
   *  the feed no longer holds every filing since the last call: then any page may have moved. */
  def takeMoved(): Option[Seq[(models.Cinema, String)]] = {
    // A filing after `at` is in `since` and comes again next call: drafted twice, never missed. Each caller reads from
    // the position the last one left, so two at once cover every filing between them (some twice), none skipped.
    val at    = filings.version
    val since = filings.changedSince(takenAt.getAndSet(at))
    since.map(_.toSeq.sorted.flatMap(key => cinemasOf.iterator.flatMap { case (group, cinemas) =>
      VenuePageIndex.pageOf(key, group).iterator.flatMap(page => cinemas.map(_ -> page)) }))
  }
}
