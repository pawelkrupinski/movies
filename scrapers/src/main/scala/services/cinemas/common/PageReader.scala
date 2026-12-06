package services.cinemas.common

import models.Cinema

/**
 * What reads a film's detail page: a venue's own client ([[DetailEnricher]], `ownVenue` its venue), or a MARKET-WIDE
 * reader of a listings site's or a chain's one page per film ([[FlicksFilmPages]], [[services.cinemas.uk.PicturehouseFilmPages]]:
 * no venue), registered for its market whatever venue reads what today ([[PageReaders]]).
 */
trait PageReader {
  /** The venue whose own pages it reads; none for a market-wide reader. */
  def ownVenue: Option[Cinema]
  /** The dedup/freshness scope of its pages: a venue's own, a chain's, a market's. */
  def detailGroup: String
  /** Whether the identity model should WAIT for the page before resolving a listing linking it (the worker's
   *  `services.identityvenuepages.VenuePageWait`). True (the default) when the page supplies identity hints (director /
   *  original title / production year): resolving on the listing while the page carrying its year and director is in
   *  flight is how a guess gets made. False for a page that is purely display enrichment (synopsis / poster / trailer):
   *  its listing waits only until the page has been tried. */
  def defersTmdbResolution: Boolean = true
  /** Does what it reads land on the slot of the venue whose listing links the page — not on a chain's network slot
   *  ([[DetailEnricher.detailTarget]])? A market-wide page lands on every venue slot naming it. */
  def landsOnVenueSlot: Boolean = true
  /** For a market-wide reader: is `ref` one of its pages, whichever venue's listing links it? */
  def sharesPage(ref: String): Boolean = false
  /** Fetch + parse one film's detail by the reference the listing scrape left on the movie (its `filmUrl`). None on
   *  failure/absence, so the task stays stale and is retried rather than recording an empty result as fresh.
   *
   *  A client MAY let a durable `HttpStatusException` (404/410) escape instead of folding it into None — that is how it
   *  opts into [[DetailFetchOutcome.Gone]] and stops the handler retrying a dead page every tick. Swallowing it stays
   *  correct, just noisier. */
  def fetchFilmDetail(ref: String): Option[FilmDetail]
}
