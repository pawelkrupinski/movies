package controllers

import java.util.Locale

import models.{Country, TmdbId}
import models.StoredMovieRecord
import play.api.mvc.{Cookie, RequestHeader}
import services.attempts.EnrichmentAttemptReader
import services.cadence.RatingCadenceReader
import services.movies.{MovieChangeFeed, MovieListingReader, MovieRepositoryReader}


/**
 * Everything a `/debug` page reads, bound to ONE country's Mongo database — the
 * corpus (`movies`), the task queue and the rating-cadence collection. The
 * read-model dump is [[DebugReadModels]]'.
 *
 * Every one of those reads can be a SNAPSHOT: with `MONGODB_MOVIES_MIRROR_URI`
 * set they all resolve against the local mirror, which serves a page that looks
 * live whatever state the sync is in — hence [[MirrorFreshness]], which the
 * navbar renders so the page states its own age.
 *
 * The whole-collection reads — the corpus listing and the cadence records — are
 * functions returning a [[DebugSnapshot]], so the wiring decides per stack whether
 * one is read per request ([[DebugSnapshot.readNow]]: every spec) or served from a
 * [[RefreshingSnapshot]] (anything read off the mirror, where the read scales with
 * the corpus). The default listing reads per request.
 */
final class DebugStack(
  val country:               Country,
  val movieRepository:       MovieRepositoryReader & MovieChangeFeed,
  val ratingCadenceReader:   RatingCadenceReader,
  val attemptReader:         EnrichmentAttemptReader,
  // How its whole-collection reads are served, and how far behind the local read-mirror they are. Defaults to every read
  // straight from the source: prod, and every test that wires a stack by hand, have no copy that could be stale.
  snapshots:                  DebugStack.Snapshots = DebugStack.Snapshots(),
  // What the default listing's each read takes the latest title year off, once (CLAUDE.md, "Read once").
  clock:                      java.time.Clock,
  urls: SiteUrls
) {
  /** The `movies` corpus without showtimes — the `/debug` table, and the titles
   *  `/debug/cadence` names its films by. */
  val listing: () => DebugSnapshot[CorpusListing] =
    snapshots.corpusListing.getOrElse(DebugSnapshot.readNow(snapshots.mirrorFreshness)(CorpusListing.read(movieRepository, urls)(using services.evidence.LatestTitleYear.of(clock))))

  /** Every `rating_cadence` record — `/debug/cadence`. */
  val ratingCadence: () => DebugSnapshot[Seq[(String, models.RatingChangeStats)]] =
    snapshots.ratingCadenceSnapshot.getOrElse(DebugSnapshot.readNow(snapshots.mirrorFreshness)(ratingCadenceReader.all()))

  /** A film's per-source enrichment log, read from this stack's attempt and cadence stores ([[FilmAttemptReport]]). */
  def attemptReport(tmdbId: Option[TmdbId])(using scala.concurrent.ExecutionContext): scala.concurrent.Future[Seq[SourceAttemptStatus]] =
    FilmAttemptReport.buildFrom(tmdbId, attemptReader, ratingCadenceReader)
}

object DebugStack {
  /** How a stack's whole-collection reads are served: how far behind the read-mirror they are, and the corpus listing and
   *  cadence records a wiring serves from a [[RefreshingSnapshot]] in place of reading per request. */
  final case class Snapshots(mirrorFreshness: MirrorFreshness = MirrorFreshness.notMirrored,
                             corpusListing: Option[() => DebugSnapshot[CorpusListing]] = None,
                             ratingCadenceSnapshot: Option[() => DebugSnapshot[Seq[(String, models.RatingChangeStats)]]] = None)
}

/** The `/debug` corpus table's rows, RENDERED: a row is a pure function of its record,
 *  and rendering ~2k of them (every derived `MovieRecord` field per row) was most of
 *  a `/debug` load once the read itself was snapshotted — so a snapshot renders them
 *  once, off the request path. */
final case class DebugCorpusTable(size: Int, rows: String)

object DebugCorpusTable {
  def of(records: Seq[StoredMovieRecord], normalizer: services.titles.TitleNormalizer, urls: SiteUrls)(using city: models.City, latestYear: services.evidence.LatestTitleYear): DebugCorpusTable = {
    given SiteUrls = urls
    // Flattened to ONE string: a `fill`ed `Html` is a tree of thousands of fragments that
    // every page render walks again to rebuild the same text.
    DebugCorpusTable(records.size,
      play.twirl.api.HtmlFormat.fill(records.sortBy(_.title.toLowerCase(Locale.ROOT)).map(views.html._debugRow(_, normalizer, latestYear))).body)
  }
}

/** One read of the corpus, in the two shapes the debug pages use it. */
final case class CorpusListing(table: DebugCorpusTable, titleByTmdb: Map[TmdbId, String])

object CorpusListing {
  /** The listing of `movieRepository`, its showtimes stripped in-process ([[MovieListingReader.stripping]]): a store
   *  with no listing read of its own (the in-memory one). */
  def read(movieRepository: MovieRepositoryReader, urls: SiteUrls)(using services.evidence.LatestTitleYear): CorpusListing =
    read(MovieListingReader.stripping(movieRepository), movieRepository.normalizer, urls)

  /** The listing `listing` reads, its rows titled under `normalizer`, the rules they were keyed by. */
  def read(listing: MovieListingReader, normalizer: services.titles.TitleNormalizer, urls: SiteUrls)(using latestYear: services.evidence.LatestTitleYear): CorpusListing = {
    val records = listing.findAllForListing()
    // The table is the global corpus; its only use for a city is the /movie fallback
    // link on a row with no live showtimes anywhere — the default city, as before.
    CorpusListing(DebugCorpusTable.of(records, normalizer, urls)(using models.Poznan, latestYear),
      records.flatMap(r => r.record.tmdbId.map(_ -> r.title)).toMap)
  }
}

/**
 * Which country's data the `/debug` pages read, per request.
 *
 * In prod (and every controller test) there is a single stack — the
 * deployment's own country — and the switch is off: a `?country=` param is
 * ignored. Locally in Dev the wiring builds one stack per switchable country so
 * the debug pages can hop between countries' corpora SAME-ORIGIN via
 * `?country=xx`, instead of the navbar navigating to the other country's
 * production deployment (which serves prod-mode and 404s every `/debug` route).
 *
 * Resolution order in Dev: the `?country=` query param wins (and is stamped into
 * a sticky cookie so the plain `<a>` tab links keep the selection), then the
 * cookie, then the boot country. An unknown or not-wired code falls back to the
 * boot country.
 */
final class DebugCountries private (
  bootCountry: Country,
  stacks:      Map[Country, DebugStack],
  environment: play.api.Mode,
) {
  /** Whether the Dev-only same-origin switch is live: Dev mode AND more than one
   *  country wired. The debug navbar renders the `?country=` switcher only then;
   *  otherwise it keeps the prod cross-deployment links. */
  val switchable: Boolean = DevMode.enabled(environment) && stacks.sizeIs > 1

  /** The country this request's `/debug` view should read. Always the boot
   *  country when the switch is off. */
  def resolve(request: RequestHeader): Country =
    if !switchable then bootCountry
    else queryCountry(request).orElse(cookieCountry(request)).getOrElse(bootCountry)

  def stackFor(country: Country): DebugStack = stacks.getOrElse(country, stacks(bootCountry))

  /** When the request carried an explicit `?country=`, the cookie to persist that
   *  selection across the plain tab links; `None` otherwise (nothing to stamp). */
  def selectionCookie(request: RequestHeader): Option[Cookie] =
    if !switchable then None
    else queryCountry(request).map(c => Cookie(DebugCountries.CookieName, c.code, httpOnly = false))

  private def queryCountry(request: RequestHeader): Option[Country] =
    request.getQueryString("country").flatMap(Country.byCode).filter(stacks.contains)

  private def cookieCountry(request: RequestHeader): Option[Country] =
    request.cookies.get(DebugCountries.CookieName).flatMap(c => Country.byCode(c.value)).filter(stacks.contains)
}

object DebugCountries {
  /** Client-readable cookie (not httpOnly) that persists the switched country
   *  across the debug navbar's plain tab links + the SSE stream request. */
  val CookieName = "debugCountry"

  /** The single-country holder — prod and every controller test. One stack, no
   *  switching: a `?country=` param is ignored. */
  def single(bootStack: DebugStack): DebugCountries =
    new DebugCountries(bootStack.country, Map(bootStack.country -> bootStack), play.api.Mode.Prod)

  /** The boot stack plus any Dev-only extra per-country stacks. `environment` gates
   *  the switch; when false only the boot stack is ever selected. */
  def of(bootStack: DebugStack, extras: Map[Country, DebugStack], environment: play.api.Mode): DebugCountries =
    new DebugCountries(bootStack.country, extras + (bootStack.country -> bootStack), environment)
}
