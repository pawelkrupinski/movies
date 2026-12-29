package clients.tools

import tools.{AtomicFiles, HttpReply}

import java.io.File
import java.net.URI
import java.nio.file.{Files, Path, Paths}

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
    val ignored    = if foldYear then IgnoredParameters else IgnoredParameters -- YearParameters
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
    val headersHash = if headerNames.isEmpty then "" else s".h${headerNames.toList.sorted.mkString(",").hashCode.toHexString}"
    bodyHash + headersHash
  }

  /** The header names a request was sent with, as its file name spells them. */
  def headerNames(headers: Map[String, String]): Set[String] = headers.keySet.map(_.toLowerCase(java.util.Locale.ROOT))

  /** The recorded file that answers the request, if the tree under `root` holds one. */
  def find(root: String, url: String, body: Option[String], headerNames: Set[String], foldYear: Boolean): Option[Path] =
    firstExisting(candidates(root, url, body, headerNames, foldYear))

  /** The first of `candidates` a file exists at, case-exactly. */
  def firstExisting(candidates: Seq[String]): Option[Path] = candidates.map(Paths.get(_)).find(existsCaseExact)

  /** Every file name a reader tries for a request, in the order it tries them (the first that exists answers): the
   *  query-fingerprinted forms, the bare ones, the path itself, each with the extensions a recording writes, then the same
   *  with the trailing slash stripped. */
  def candidates(root: String, url: String, body: Option[String], headerNames: Set[String], foldYear: Boolean): Seq[String] = {
    val uri  = new URI(url)
    val path = uri.getPath.stripPrefix("/")
    val base = s"$root/${uri.getHost}/$path"
    // Some fixtures (Rialto) were recorded under URLs with trailing slashes
    // and use the hidden-file-inside-directory convention (`wydarzenie/.NNN`);
    // others (Apollo detail pages) want the slash stripped so the fixture
    // can sit at the parent level (`kino/<slug>.content` alongside other
    // slugs in `kino/`). Try both forms — slashed base first (preserves
    // existing fixtures), then slash-stripped base.
    val trimmedBase = base.stripSuffix("/")
    // Match `FixtureTree.fileFor`: try the query-fingerprinted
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
    val querySuffix  = s".${FixtureTree.stableQueryFingerprint(rawQuery.getOrElse(""), foldYear)}"
    val bodySuffix   = FixtureTree.bodySuffix(body, headerNames)
    val key          = s"$querySuffix$bodySuffix"
    val bareKey      = bodySuffix  // no query → no fingerprint, just body hash (if any)
    Seq(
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
  }

  /** macOS APFS is case-insensitive, so `Files.exists` happily resolves a
   *  fixture requested with the wrong case (e.g. a client slug `"OPOLSKIELAMY"`
   *  against the recorded `opolskielamy.content`). Case-sensitive Linux CI
   *  404s on the same lookup, so the bug stays invisible until CI. Enforce
   *  case-exact matching here so a mis-cased URL fails the SAME way on a dev
   *  Mac as it does on CI: `toRealPath` reports the on-disk casing of every
   *  path component, which we compare component-by-component to the request. */
  def existsCaseExact(p: Path): Boolean =
    Files.isRegularFile(p) && {
      val real = p.toRealPath()
      val want = p.toAbsolutePath.normalize
      real.getNameCount == want.getNameCount &&
        (0 until want.getNameCount).forall(i => real.getName(i).toString == want.getName(i).toString)
    }

  /** Where the recorder writes the response to this request: `fixtureKey` under the tree's `root`. */
  def recordedFile(root: String, url: String, body: Option[String], foldYear: Boolean, headerNames: Set[String]): File =
    new File(s"$root/${fixtureKey(url, body, foldYear, headerNames)}")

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
   *  directory, write to `<x>.content` instead. `FixtureTree.candidates` already
   *  tries `base`, `base.html`, `base.content` in order, so the read path
   *  finds the renamed file without any further change. */
  def write(file: File, content: Array[Byte], reply: HttpReply = HttpReply("")): Unit = {
    renameAncestorIfFile(file)
    file.getParentFile.mkdirs()
    val target = if file.exists() && file.isDirectory then contentSibling(file) else file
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
    while ancestor != null && !ancestor.exists() do ancestor = ancestor.getParentFile
    if ancestor != null && ancestor.isFile then {
      val renamed = contentSibling(ancestor)
      if renamed.exists() then { ancestor.delete(); ReplySidecar.forget(ancestor.toPath) }
      else if ancestor.renameTo(renamed) then ReplySidecar.move(ancestor.toPath, renamed.toPath)
    }
  }

  private def contentSibling(f: File): File =
    new File(f.getParentFile, s"${f.getName}.content")

  /** Whether `host` is one of `hosts` or a subdomain of one (`www.x` matches `x`; an unrelated `*.y` does not). */
  def hostIn(hosts: Set[String], host: String): Boolean = hosts.exists(h => host == h || host.endsWith("." + h))
}
