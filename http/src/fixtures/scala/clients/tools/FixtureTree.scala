package clients.tools

import java.net.URI

/** The ONE notion of a recorded fixture tree: how a request is named on disk (its key), and -- below -- where a reader
 *  looks for it and how a writer lays it down. [[RecordingHttpFetch]] writes a tree, [[FakeHttpFetch]] and the replay
 *  legs read it, and all of them spell a file's name here. */
object FixtureTree {
  /** Query parameters that aren't semantically distinguishing for fixture
   *  replay — stripped before fingerprinting so the fixture filename
   *  stays stable across users, scrape orders, and other rotating
   *  state. Two flavours:
   *
   *  Auth: `api_key`, `apikey`, `access_token`, `token` — rotate per
   *  developer / token refresh.
   *
   *  TMDB year filters: `year`, `primary_release_year` — server-side
   *  filters on `/3/search/movie`. The recording runs scrapers in
   *  parallel on the fetch executor, so whichever cinema completes
   *  `recordCinemaScrape` first determines the canonical CacheKey's
   *  year (Multikino's `year=None` wins if it finishes ahead of
   *  CinemaCity's `year=Some(2026)`, and vice versa). A sequential
   *  test run gets a different winner, so the URL `TmdbClient.search`
   *  emits has different year parameters at recording vs test. The
   *  *response* doesn't materially differ for our parser — pickBest
   *  filters the results anyway — so we fold both URL flavours onto a
   *  single fixture file and avoid the order-of-scrape coupling. */
  private lazy val IgnoredParameters = CredentialParameters ++ YearParameters

  /** The auth parameters a fixture's key never hashes, whatever `foldYear` says (matched by exact name): a URL whose
   *  credential is one of these names the same fixture with it masked as with the real key — what lets a hermetic
   *  leg list such a gap masked and a fill find, and record, it (`MissingFixtures.listedAs`). */
  lazy val CredentialParameters: Set[String] = Set("api_key", "apikey", "access_token", "token")

  /** Hash the meaningful (non-ignored) parts of a raw query string.
   *  Shared between `RecordingHttpFetch` (write side) and
   *  `FakeHttpFetch` (read side) so writer and reader agree on which
   *  file to look up. Rotating auth parameters (`api_key`, `access_token`, …) are
   *  stripped, so fixtures recorded with one developer's key are found with another's. */
  def stableQueryFingerprint(rawQuery: String): String = stableQueryFingerprint(rawQuery, foldYear = true)

  /**
   * `foldYear = false` keeps `year` / `primary_release_year` in the fingerprint.
   *
   * The default folds them, for the reason argued above: the cinema-scrape corpus
   * emits a year that varies with scrape order, and the TMDB responses did not
   * materially differ. That reasoning does NOT hold for the enrichment corpus,
   * where the two forms are the whole mechanism — measured on Poland,
   * `?query=Cicha+noc&year=2026` returns `total_results: 0` while the yearless
   * form returns 16 results, and `TmdbClient` relies on exactly that difference
   * (`searchUnique` falls back to yearless, `searchYearExactTop` requires the
   * year-scoped hit). Folding them there would collapse two materially different
   * responses onto one file and let whichever won be replayed for both, which can
   * resolve a film the year-scoped search was refusing.
   */
  def stableQueryFingerprint(rawQuery: String, foldYear: Boolean): String = {
    val ignored    = if (foldYear) IgnoredParameters else IgnoredParameters -- YearParameters
    val meaningful = rawQuery
      .split("&")
      .filterNot(p => ignored.exists(name => p.startsWith(s"$name=")))
      .sorted  // canonicalise parameter order so URL-builder differences don't matter
    meaningful.mkString("&").hashCode.toHexString
  }

  private val YearParameters = Set("year", "primary_release_year")

  /** Where, relative to a tree's root, the recorder writes the response to this request:
   *  `host/path` plus the query fingerprint and the POST body hash. The ONE spelling of a
   *  fixture's name, so a replay that finds nothing can say exactly which file it wanted
   *  (`HermeticHttpLeaf`) rather than leaving a URL for somebody to fingerprint by hand. */
  def fixtureKey(url: String, body: Option[String] = None, foldYear: Boolean = true, headerNames: Set[String] = Set.empty): String = {
    val uri = new URI(url)
    val path = uri.getPath.stripPrefix("/")
    // Suffix with a fingerprint of the query string, so distinct queries
    // to the same path (`/3/search/movie?query=Prada` vs `…?query=Belle`,
    // `/api/v1/live/search?query=Foo` vs `…?query=Bar`) get distinct
    // fixture files instead of overwriting each other. `RecordingHttpFetch`
    // used to key by path alone — Prada's search response was therefore
    // lost when the next query overwrote `/3/search/movie`.
    val querySuffix = Option(uri.getRawQuery).map(q => s".${stableQueryFingerprint(q, foldYear)}").getOrElse("")
    s"${uri.getHost}/$path$querySuffix${bodySuffix(body, headerNames)}"
  }

  /** The part of a request's file name that is its POST body and the headers it was sent with: the body's hash, then -- for a
   *  request sent with headers, which is a request apart from the same one without -- the hash of their sorted names
   *  (never their values, which may be credentials). No headers, the suffix every recorded file already has. */
  def bodySuffix(body: Option[String], headerNames: Set[String]): String = {
    val bodyHash    = body.map(b => s".${b.hashCode.toHexString}").getOrElse("")
    val headersHash = if (headerNames.isEmpty) "" else s".h${headerNames.toList.sorted.mkString(",").hashCode.toHexString}"
    bodyHash + headersHash
  }

  /** The header names a request was sent with, as its file name spells them. */
  def headerNames(headers: Map[String, String]): Set[String] = headers.keySet.map(_.toLowerCase(java.util.Locale.ROOT))
}
