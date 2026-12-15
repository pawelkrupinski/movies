package clients.tools

import settings.FixtureRoot
import tools.{AtomicFiles, ForwardingHttpFetch, HttpFetch, HttpReply}

import java.io.File
import java.net.URI
import java.nio.charset.StandardCharsets

/** Pass-through `HttpFetch` that also writes every response body to a
 *  fixture file under `test/resources/fixtures/$fixtureDirectory/`. Used by
 *  `RecordAllDataToFixture` to capture every byte every client would
 *  fetch in normal operation, on disk and replayable via
 *  `FakeHttpFetch`.
 *
 *  POST is supported (not just GET) so the IMDb GraphQL endpoint —
 *  `ImdbClient.lookup` POSTimestamp to caching.graphql.imdb.com — gets
 *  recorded too. POST bodies don't fit naturally into the URL-keyed
 *  fixture tree, so we key the POST file by the URL plus a body hash;
 *  in practice the GraphQL endpoint's POST body uniquely identifies
 *  the imdbId, so one file per id is what we want.
 *
 *  The delegate is any `HttpFetch`, not just `RealHttpFetch`: a
 *  residential-proxy chain (`ProxyChain.paidEgressChain`)
 *  is an `HttpFetch` whose proxy leg fetches through its own client, bypassing
 *  the recorder when recording sits *inside* the chain as the direct fallback.
 *  Wrapping the whole chain instead records the response keyed by the request
 *  (target) URL regardless of which leg served it. See `RecorderChainCaptureSpec`.
 *
 *  Every member reaches the delegate as asked -- headers, a reply's content type, a note about it -- and every answer
 *  it gives is recorded.
 */
/** @param foldYear fold `year`/`primary_release_year` out of the fixture key. The
 *        default matches the cinema corpus, where the year varies with scrape
 *        order and the responses do not materially differ. ENRICHMENT fixtures
 *        must pass `false`: the year-scoped and yearless TMDB searches return
 *        materially different bodies (measured: 0 results vs 16) and `TmdbClient`
 *        depends on the difference, so folding them would collapse two answers
 *        onto one file. Must match the `FakeHttpFetch` that reads them back. */
class RecordingHttpFetch(fixtureDirectory: String, delegate: HttpFetch, foldYear: Boolean = true,
    root: FixtureRoot = FixtureRoot.RepositoryRelative) extends ForwardingHttpFetch {
  val fixtureRoot = root.of(fixtureDirectory)

  protected def next(url: String): HttpFetch = delegate
  protected def around[T](url: String)(call: HttpFetch => T): T = call(delegate)

  // Record the RAW wire bytes, not the UTF-8-decoded String. A legacy
  // single-byte page (Kino Charlie / Kino Pod Baranami ship raw ISO-8859-2
  // with no charset declared) decodes lossily under UTF-8 — every Polish
  // letter collapses to `U+FFFD` — so writing `delegate.get(url).getBytes`
  // bakes that loss into the fixture and the scraper's `getBytes` decode of
  // it can never recover the title. Going through `delegate.getBytes` keeps
  // the wire bytes intact; the scraper applies the right charset on replay.
  // For genuinely-UTF-8 upstreams this is identical to the old path.
  override def get(url: String): String = {
    val bytes = delegate.getBytes(url)
    write(fileFor(url), bytes)
    new String(bytes, StandardCharsets.UTF_8)
  }

  override def getBytes(url: String): Array[Byte] = {
    val bytes = delegate.getBytes(url)
    write(fileFor(url), bytes)
    bytes
  }

  // A header-bearing GET (Flicks' `is-ajax-call`) reaches the delegate WITH its headers: the inherited
  // default dropped them and recorded the page a header-less request gets instead.
  override def get(url: String, headers: Map[String, String]): String =
    recorded(fileFor(url))(HttpReply(delegate.get(url, headers))).body

  // A reply is recorded as the reply the delegate answers, whole: its body, and its content type and final URL beside it
  // ([[ReplySidecar]]). A header-less one used to take the raw-byte path `get` takes, so that the remembered verdicts a
  // replay reads were filed under the BYTES request (Metacritic, Rotten Tomatoes: a GET key no recording holds missed
  // every slug probe hermetically, convergence #2024) -- and that path carries no content type. The key is the cache's to
  // choose now: `CachingEnrichmentFetch.getReply` files a header-less reply under BYTES.
  override def getReply(url: String, headers: Map[String, String]): HttpReply =
    recorded(fileFor(url))(delegate.getReply(url, headers))

  override def post(url: String, body: String, contentType: String): String =
    recorded(fileFor(url, Some(body)))(HttpReply(delegate.post(url, body, contentType))).body

  // A POST sent with headers is a request apart from the header-less one of the same URL and body: its own file.
  override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String =
    recorded(fileFor(url, Some(body), headers))(HttpReply(delegate.post(url, body, contentType, headers))).body

  override def postReply(url: String, body: String, contentType: String): HttpReply =
    recorded(fileFor(url, Some(body)))(delegate.postReply(url, body, contentType))

  private def recorded(file: File)(reply: HttpReply): HttpReply = {
    write(file, reply.body.getBytes(StandardCharsets.UTF_8), reply)
    reply
  }

  private def fileFor(url: String, body: Option[String] = None, headers: Map[String, String] = Map.empty): File =
    new File(s"$fixtureRoot/${RecordingHttpFetch.fixtureKey(url, body, foldYear, RecordingHttpFetch.headerNames(headers))}")

  /** Write the recorded body to disk, resolving filesystem-path conflicts
   *  between URLs where one is a prefix of the other. Two TMDB endpoints
   *  illustrate the case:
   *
   *    GET /3/movie/931285             →  /3/movie/931285        (leaf file)
   *    GET /3/movie/931285/external_ids →  /3/movie/931285/external_ids
   *
   *  The second wants `/3/movie/931285` to be a *directory*; the first
   *  wrote it as a *file*. Whichever runs second hits `IOException: Not a
   *  directory` / `Is a directory`, the response body never lands on
   *  disk, `MovieService.runTmdbStage` catches the IOException and
   *  schedules a 30-s retry — which then races against the worker's
   *  shutdown and either re-fails or gets rejected silently. Recording
   *  loses every fixture for the affected row.
   *
   *  Resolution: when a write needs `<x>` to be a directory but `<x>` is
   *  a regular file, rename the file to `<x>.content` (so it lives as a
   *  sibling). When a write needs `<x>` as a file but `<x>` is already a
   *  directory, write to `<x>.content` instead. `FakeHttpFetch.get` already
   *  tries `base`, `base.html`, `base.content` in order, so the read path
   *  finds the renamed file without any further change. */
  private def write(file: File, content: Array[Byte], reply: HttpReply = HttpReply("")): Unit = {
    renameAncestorIfFile(file)
    file.getParentFile.mkdirs()
    val target = if (file.exists() && file.isDirectory) contentSibling(file) else file
    // Whole or not at all: a gap-fill leg's order passes each record the answer they share to the
    // same file while the others replay it, and written in place a pass read it mid-truncate and
    // scored /m/eternity_2025 with no Tomatometer where its siblings read 76 (run 38498856157).
    AtomicFiles.write(target.toPath, content)
    ReplySidecar.write(target.toPath, reply)
  }

  /** Walk up from `file` to find the deepest existing ancestor. If it's
   *  a regular file (would block `mkdirs` of `file.getParentFile`),
   *  rename it to `<name>.content` so the path can become a directory. */
  private def renameAncestorIfFile(file: File): Unit = {
    var ancestor: File = file.getParentFile
    while (ancestor != null && !ancestor.exists()) ancestor = ancestor.getParentFile
    if (ancestor != null && ancestor.isFile) {
      val renamed = contentSibling(ancestor)
      if (renamed.exists()) { ancestor.delete(); ReplySidecar.forget(ancestor.toPath) }
      else if (ancestor.renameTo(renamed)) ReplySidecar.move(ancestor.toPath, renamed.toPath)
    }
  }

  private def contentSibling(f: File): File =
    new File(f.getParentFile, s"${f.getName}.content")
}

object RecordingHttpFetch {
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
