package clients.tools

/** The rating sites a fixture tree treats apart, as ONE list: [[Probed]] (an unrecorded page is a 404, the replay's rule)
 *  and [[Unrecorded]] (a page too large to keep, which a recording of answers refuses) are the same sites less one and
 *  plus one each, so a site added to the base is added to both. */
object RatingHosts {
  /** Pages found by probing candidate slugs, large, and deciding no film's identity. */
  private val Pages: Set[String] = Set("metacritic.com", "rottentomatoes.com",
    // Letterboxd is asked for a slug a venue page links and Wikidata states on no item;
    // one it doesn't know is "no such film" (`LetterboxdClient`), never a gap.
    "letterboxd.com")

  /** Hosts whose resolvers find a page by PROBING candidate slugs or ids, so an unrecorded URL is a 404 rather than a
   *  recording gap (`FakeHttpFetch.missingFixture`): Filmweb probes up to ~55 candidate films. */
  val Probed: Set[String] = Pages + "filmweb.pl"

  /** Rating pages kept out of a recorded answers file (`RecordedResponses`): hundreds of kilobytes each, and irrelevant to
   *  which film a listing is. Wikidata's are its crosswalk lookups. */
  val Unrecorded: Set[String] = Pages + "wikidata.org"
}
