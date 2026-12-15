package clients.tools

import settings.FixtureRoot
import tools.{HttpFetch, HttpReply}

import java.net.URI
import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.CompletableFuture

/**
 * @param strict   throw on EVERY miss, including a TMDB search. The default
 *        synthesises an empty TMDB search result so a client falls through to its
 *        next resolution strategy — right for the recorded fixture corpus, and
 *        fatal for a fixture-FIRST fetch with a live fallback behind it: a
 *        synthesised empty is indistinguishable from success, so the fallback
 *        never fires and every unrecorded query silently resolves to nothing.
 *        That is the same "everything is tmdbNoMatch" failure the convergence
 *        suite exists to catch, arriving via the replay layer instead.
 * @param foldYear fold `year`/`primary_release_year` out of the fixture key. The
 *        default matches `RecordingHttpFetch`'s, which folds them deliberately
 *        for the cinema corpus. Enrichment fixtures must NOT: the year-scoped and
 *        yearless TMDB searches return materially different bodies (measured:
 *        0 results vs 16) and `TmdbClient` depends on the difference.
 * @param root the directory holding `fixtureDirectory` ([[FixtureRoot]]). The
 *        repository-relative default unless the run's root hands in another.
 */
class FakeHttpFetch(fixtureDirectory: String, strict: Boolean = false, foldYear: Boolean = true,
    root: FixtureRoot = FixtureRoot.RepositoryRelative) extends HttpFetch {
  // The tree's REAL path: the case-exact check below compares each candidate with its
  // `toRealPath`, so a root reached through a symlink would otherwise differ in every component
  // and replay every request as a miss.
  val fixtureRoot: String = {
    val tree = Paths.get(root.of(fixtureDirectory))
    if (Files.exists(tree)) tree.toRealPath().toString else tree.toString
  }

  override def get(url: String): String = new String(readBytes(url, body = None), "UTF-8")

  /** Raw fixture bytes — the on-disk file undecoded. Mirrors
   *  `RealHttpFetch.getBytes` so a charset-quirky client (Kino Charlie, raw
   *  ISO-8859-2) replays through the same decode path it runs in production. */
  override def getBytes(url: String): Array[Byte] = readBytes(url, body = None)

  /** POST is recorded by `RecordingHttpFetch.post` with a body-hash
   *  suffix on the filename — used to distinguish, for example, IMDb's
   *  GraphQL endpoint (`https://caching.graphql.imdb.com/`) where every
   *  call hits the same URL but the request body varies per imdbId.
   *  Mirror the same hash here so the test can replay GraphQL responses. */
  override def post(url: String, body: String, contentType: String): String =
    new String(readBytes(url, body = Some(body)), "UTF-8")

  // A reply is its recorded body and what the recording kept beside it (`ReplySidecar`): none, for every response recorded
  // before replies kept their content type and final URL.
  override def getReply(url: String, headers: Map[String, String]): HttpReply = detailed(if (headers.isEmpty) get(url) else get(url, headers), url, body = None)

  override def postReply(url: String, body: String, contentType: String): HttpReply = detailed(post(url, body, contentType), url, Some(body))

  /** A POST sent with headers was recorded in a file of its own (`RecordingHttpFetch.fixtureKey`), apart from the same POST without. */
  override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String =
    if (headers.isEmpty) post(url, body, contentType)
    else new String(readBytes(url, body = Some(body), RecordingHttpFetch.headerNames(headers)), "UTF-8")

  override def getAsync(url: String): CompletableFuture[String] =
    try CompletableFuture.completedFuture(get(url))
    catch { case e: Exception =>
      val f = new CompletableFuture[String]()
      f.completeExceptionally(e)
      f
    }

  private def readBytes(url: String, body: Option[String], headerNames: Set[String] = Set.empty): Array[Byte] = {
    val (uri, path, candidates) = candidatesFor(url, body, headerNames)
    candidates
      .map(Paths.get(_))
      .find(existsCaseExact)
      .map(p => Files.readAllBytes(p))
      .getOrElse(missingFixture(uri.getHost, path, url, candidates))
  }

  /** `text`, the body this fetch answered (through its own `get` / `post`, which a subclass may override), with what the
   *  recording kept beside the file it came from. */
  private def detailed(text: String, url: String, body: Option[String]): HttpReply =
    fileFor(url, body).fold(HttpReply(text))(ReplySidecar.read(_, text))

  /** The recorded file this fetch would answer `url` (and a POST's `body`) from, if the tree holds one. */
  def fileFor(url: String, body: Option[String] = None): Option[Path] =
    candidatesFor(url, body, Set.empty)._3.map(Paths.get(_)).find(existsCaseExact)

  private def candidatesFor(url: String, body: Option[String], headerNames: Set[String]): (URI, String, Seq[String]) = {
    val uri  = new URI(url)
    val path = uri.getPath.stripPrefix("/")
    val base = s"$fixtureRoot/${uri.getHost}/$path"
    // Some fixtures (Rialto) were recorded under URLs with trailing slashes
    // and use the hidden-file-inside-directory convention (`wydarzenie/.NNN`);
    // others (Apollo detail pages) want the slash stripped so the fixture
    // can sit at the parent level (`kino/<slug>.content` alongside other
    // slugs in `kino/`). Try both forms — slashed base first (preserves
    // existing fixtures), then slash-stripped base.
    val trimmedBase = base.stripSuffix("/")
    // Match `RecordingHttpFetch.fileFor`: try the query-fingerprinted
    // form first so search-style endpoints (TMDB `/3/search/movie?query=…`,
    // Filmweb `/api/v1/live/search?query=…`) find the per-query file
    // recorded for THIS specific query. Fall back to the bare path for
    // older fixtures and for path-only URLs (no query, e.g. cinema HTML
    // pages) where one file per path is enough.
    //
    // Two fingerprint shapes coexist in the corpus because of how
    // RecordingHttpFetch handled an empty query historically:
    //   - URLs with `?api_key=…` only → stripped to "" → hashCode 0
    //     → fixture written as `<path>.0` (TMDB `/external_ids`, etc.).
    //   - URLs with no query at all  → suffix omitted entirely → fixture
    //     written as `<path>` (IMDb GraphQL POSTimestamp at the root path).
    // After the v4-bearer TMDB move the URLs now match the second
    // shape, so emit BOTH candidate sets when there's no raw query —
    // one with the `.0` suffix (existing TMDB fixtures) and one bare
    // (existing IMDb / cinema-HTML fixtures).
    val rawQuery     = Option(uri.getRawQuery)
    val querySuffix  = s".${RecordingHttpFetch.stableQueryFingerprint(rawQuery.getOrElse(""), foldYear)}"
    val bodySuffix   = RecordingHttpFetch.bodySuffix(body, headerNames)
    val key          = s"$querySuffix$bodySuffix"
    val bareKey      = bodySuffix  // no query → no fingerprint, just body hash (if any)
    val candidates = Seq(
      s"$base$key",
      s"$base$key.html",
      s"$base$key.json",
      s"$base$key.content",
      s"$base$bareKey",
      s"$base$bareKey.html",
      s"$base$bareKey.json",
      s"$base$bareKey.content",
      base,
      s"$base.html",
      s"$base.json",
      s"$base.content",
      s"$trimmedBase$key",
      s"$trimmedBase$key.html",
      s"$trimmedBase$key.json",
      s"$trimmedBase$key.content",
      s"$trimmedBase$bareKey",
      s"$trimmedBase$bareKey.html",
      s"$trimmedBase$bareKey.json",
      s"$trimmedBase$bareKey.content",
      trimmedBase,
      s"$trimmedBase.html",
      s"$trimmedBase.json",
      s"$trimmedBase.content"
    ).distinct
    (uri, path, candidates)
  }

  /** macOS APFS is case-insensitive, so `Files.exists` happily resolves a
   *  fixture requested with the wrong case (e.g. a client slug `"OPOLSKIELAMY"`
   *  against the recorded `opolskielamy.content`). Case-sensitive Linux CI
   *  404s on the same lookup, so the bug stays invisible until CI. Enforce
   *  case-exact matching here so a mis-cased URL fails the SAME way on a dev
   *  Mac as it does on CI: `toRealPath` reports the on-disk casing of every
   *  path component, which we compare component-by-component to the request. */
  private def existsCaseExact(p: Path): Boolean =
    Files.isRegularFile(p) && {
      val real = p.toRealPath()
      val want = p.toAbsolutePath.normalize
      real.getNameCount == want.getNameCount &&
        (0 until want.getNameCount).forall(i => real.getName(i).toString == want.getName(i).toString)
    }

  /** A missing **TMDB search** fixture means that query was simply never
   *  recorded — and in production an unknown query returns an empty result set,
   *  not an error. Mirror that: replay an empty TMDB search response so callers
   *  fall through to their next resolution strategy (originalTitle search,
   *  director-walk) deterministically, instead of the lookup throwing and the
   *  row's fate hinging on whether a sibling happened to resolve first (the
   *  PageSnapshot/e2e flake).
   *
   *  A missing **rating-site page** fixture is the same idea one step further.
   *  These resolvers work by PROBING — ~20 candidate slugs per title for
   *  Metacritic and Rotten Tomatoes, up to ~55 candidate films for Filmweb (see
   *  `UnresolvedPolicy.Remember`) — of which at most one exists. The recorder can
   *  only ever capture that one — every losing candidate is an unrecorded URL by
   *  construction, and in production each answers 404. So for these hosts "no
   *  fixture" means 404, not "the recording is broken". This used to be masked:
   *  the clients swallowed the FileNotFoundException into `None` and the ladder
   *  walked on regardless. Now that a failed read propagates
   *  ([[tools.ReadOutcome]]), the fake has to state the distinction itself or
   *  the first losing probe aborts the whole ladder.
   *
   *  A genuinely missing fixture for the WINNING slug still surfaces — as the
   *  spec's own assertion that the score/URL resolved, which is the check that
   *  actually matters. Every other endpoint still throws: a missing detail /
   *  ratings-API / cinema-HTML fixture is a real recording gap.
   */
  private def missingFixture(host: String, path: String, url: String, candidates: Seq[String]): Array[Byte] =
    if (!strict && host == "api.themoviedb.org" && path.startsWith("3/search/"))
      """{"page":1,"results":[],"total_pages":1,"total_results":0}""".getBytes("UTF-8")
    // IMDb's suggestion endpoint is a SEARCH endpoint, so it takes the same rule:
    // an unrecorded query is one that was never asked during recording, and in
    // production an unknown query returns an empty candidate list (HTTP 200),
    // never an error. Without this, every film TMDB has no imdbId for — exactly
    // the films ImdbIdResolver exists to serve — aborts its whole enrichment
    // chain on the first unrecorded title, taking its Metacritic and Filmweb
    // resolution down with it.
    else if (!strict && host == "v3.sg.media-imdb.com" && path.startsWith("suggestion/"))
      """{"d":[]}""".getBytes("UTF-8")
    // IMDb's GraphQL endpoint, same rule again. Its fixtures are keyed by request
    // BODY hash (one per imdbId), so an id never queried during recording has no
    // file — and in production IMDb answers an unknown id with HTTP 200 and a null
    // title, not an error. Replay exactly that; `parseRating`/`parseDetails`
    // already read it as "no rating".
    else if (!strict && host == "caching.graphql.imdb.com")
      """{"data":{"title":null}}""".getBytes("UTF-8")
    // The id-crosswalk SEARCHES the IMDb-id and TMDB ladders end on — Wikidata's
    // `list=search` and Cinemeta's catalogue search — take the same rule: an unrecorded
    // query was never asked during recording, and production answers an unknown one
    // with an empty result (HTTP 200; bodies as recorded). These were invisible while
    // the clients swallowed every failure into None; now that a rung's failure is
    // remembered (`AnswerLadder`), a recording gap here would read as an outage and
    // leave every unidentified film's lookup "not concluded".
    else if (!strict && host == "www.wikidata.org" && url.contains("list=search"))
      """{"batchcomplete":"","query":{"searchinfo":{"totalhits":0},"search":[]}}""".getBytes("UTF-8")
    else if (!strict && host == "v3-cinemeta.strem.io" && path.contains("/search="))
      """{"metas":[]}""".getBytes("UTF-8")
    else if (!strict && FakeHttpFetch.ProbedRatingHosts.exists(h => host == h || host.endsWith("." + h)))
      throw new tools.HttpStatusException(404, "GET", url, None)
    else throw new java.io.FileNotFoundException(
      s"No fixture file for $url — tried:\n  ${candidates.mkString("\n  ")}")
}

object FakeHttpFetch {
  /** Hosts whose resolvers find a page by PROBING candidate slugs or ids, so an
   *  unrecorded URL is a 404 rather than a recording gap. See `missingFixture`. */
  private[tools] val ProbedRatingHosts: Set[String] =
    Set("metacritic.com", "rottentomatoes.com", "filmweb.pl",
      // Letterboxd is asked for a slug a venue page links and Wikidata states on no item;
      // one it doesn't know is "no such film" (`LetterboxdClient`), never a gap.
      "letterboxd.com")
}
