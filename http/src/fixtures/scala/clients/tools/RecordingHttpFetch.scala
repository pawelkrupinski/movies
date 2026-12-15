package clients.tools

import settings.FixtureRoot
import tools.{ForwardingHttpFetch, HttpFetch, HttpReply}

import java.io.File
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
    FixtureTree.write(fileFor(url), bytes)
    new String(bytes, StandardCharsets.UTF_8)
  }

  override def getBytes(url: String): Array[Byte] = {
    val bytes = delegate.getBytes(url)
    FixtureTree.write(fileFor(url), bytes)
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
    FixtureTree.write(file, reply.body.getBytes(StandardCharsets.UTF_8), reply)
    reply
  }

  private def fileFor(url: String, body: Option[String] = None, headers: Map[String, String] = Map.empty): File =
    FixtureTree.recordedFile(fixtureRoot, url, body, foldYear, FixtureTree.headerNames(headers))
}
