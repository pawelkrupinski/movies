package services.enrichment

import tools.Spaces.trimmed
import models.ImdbId
import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import java.time.Instant
import java.util.Locale

import scala.concurrent.duration.*
import scala.util.control.NonFatal

import play.api.libs.json.*
import services.titles.SamePerson
import services.titles.{TitleMatch, YearAgreement, YearWindow}
import tools.{HttpFetch, HttpRead, ReadOutcome, TextNormalization}

/**
 * Feature-gated OMDb (omdbapi.com) client that recovers an IDENTIFIER, not a
 * rating value: an IMDb id, resolved with the same rigor as TMDB resolution.
 * [[ImdbRatings]] then fetches the score FROM it, so OMDb never writes a rating
 * value — one canonical writer per value. Rating-site links are their rating
 * tasks' own ([[RottenTomatoesRatings]], [[MetascoreRatings]]).
 *
 * IMDb-id resolution ([[findImdbId]]) mirrors `TmdbClient` / `ImdbIdResolver`:
 *   - `type=movie` (never a series), year-scoped when a year is known;
 *   - a candidate is ACCEPTED only when CORROBORATED — exact (normalised) title,
 *     OR an overlapping director, OR a matching year with a containing title —
 *     and never when its director or year CONTRADICTS ours;
 *   - a director-walk backstop (`?s=` search → per-candidate director check)
 *     when the single best match abstains, accepting only the LONE director
 *     match (never guessing among several).
 * This refuses the loose same-title / wrong-year / series matches a bare title
 * lookup would bind.
 *
 * Feature gate: the `OMDB_API_KEY` secret. Unset → every method short-circuits
 * to `None` WITHOUT any HTTP call (the TmdbClient pattern).
 *
 * A DEAD KEY is not asked again and again: after [[OMDbClient.RefusalsBeforePause]] refusals
 * of the key in a row (HTTP 401, "Request limit reached!", "Invalid API key!") every read fails
 * fast, without a call, for [[OMDbClient.RefusalPause]]; then ONE read probes it again (the rest
 * keep failing fast while it is in flight), and any answer — the probe's, or one from a read already
 * in flight when the pause began — lifts the pause. The free
 * key's daily quota is shared by everything holding it, and a spent one answered 401 to hundreds
 * of a recording's asks, every one of which the quota would count again once it reset (record run
 * 469, 2026-10-20). A fast failure is still a failure — never booked as "no such film".
 */
// `apiKey` is OMDB_API_KEY — handed in: the worker wiring passes its resolved value, a spec its
// stub. Unset turns the backfill off.
//
// `budget`: the fleet's daily OMDb budget ([[OmdbBudget]]) -- every request takes a permit for what it is for
// ([[OmdbAsk]]) before it goes out, and a refused permit throws [[OMDbClient.BudgetSpentException]] with no request
// made. When OMDb itself refuses the key as spent, the budget is marked spent for the day, fleet-wide.
class OMDbClient(http: HttpFetch, apiKey: Option[settings.OmdbApiKey],
    budget: OmdbBudget = OmdbBudget.Unmetered)
    extends play.api.Logging {
  import OMDbClient.*

  // Refusals of the key in a row, and until when it is not asked; any answer resets both. `probing`: a read
  // past the pause is asking OMDb whether the key works again — the only one let through until it ends.
  private val refusals    = new java.util.concurrent.atomic.AtomicInteger(0)
  private val pausedUntil = new java.util.concurrent.atomic.AtomicReference[Option[Instant]](None)
  private val probing     = new java.util.concurrent.atomic.AtomicBoolean(false)

  /** Resolve an IMDb id for a film. Tries each title spelling in turn (pass the
   *  original/English title first — OMDb is an English DB). None when the key is
   *  unset (no HTTP) or nothing is corroborated. A read that FAILED — a block, a 5xx,
   *  OMDb's own "Request limit reached!" document, a body that is not OMDb's JSON —
   *  throws, so a dead source is never booked as a miss and backed off for days. `at` is the caller's one instant
   *  (CLAUDE.md, "Read once"): the pause, the budget and a refusal's pause all read it. */
  def findImdbId(titles: Seq[String], year: Option[Int], directors: Set[String], at: Instant,
                 ask: OmdbAsk = OmdbAsk.Routine): Option[ImdbId] =
    apiKey.map(_.value).flatMap { key =>
      given Lookup = Lookup(ask, at)
      titles.map(_.trimmed).filter(_.nonEmpty).distinct.iterator
        .flatMap(t => resolveTitle(t, year, directors, key).iterator)
        .nextOption()
    }

  private def resolveTitle(title: String, year: Option[Int], directors: Set[String], key: String)(using Lookup): Option[ImdbId] = {
    // Cheap path: OMDb's single best MOVIE match, accepted only if corroborated.
    val best = byTitle(title, year, key).filter(c => corroborated(c, title, year, directors)).map(_.imdbId)
    // Director-walk backstop: when the cheap path abstains and we know a director,
    // search candidates and accept the LONE director match (never guess).
    best.orElse(if directors.nonEmpty then directorWalk(title, year, directors, key) else None)
  }

  /** OMDb's single best `type=movie` match (`?t=`), with its director credits. */
  private def byTitle(title: String, year: Option[Int], key: String)(using Lookup): Option[Candidate] =
    record[OmdbWire.Record](titleUrl(title, year, key)).flatMap(candidateFrom)

  private def directorWalk(title: String, year: Option[Int], directors: Set[String], key: String)(using Lookup): Option[ImdbId] = {
    val hits = record[OmdbWire.Search](searchUrl(title, year, key)).toSeq.flatMap(OMDbClient.searchedImdbIds).take(MaxCandidates)
    OMDbClient.soleCorroborated(hits.flatMap(id => detail(id, key)), year, directors)
  }

  /** Full record for an imdb id (director credits + title + year). */
  private def detail(imdbId: ImdbId, key: String)(using Lookup): Option[Candidate] =
    record[OmdbWire.Record](idUrl(imdbId, key)).flatMap(candidateFrom)

  /** One OMDb answer: its record, `None` when OMDb says it has none, and a throw for
   *  anything else (see [[OMDbClient.answer]]). */
  private def record[W: Reads](url: String)(using lookup: Lookup): Option[W] = {
    val probe = probeOrRefuse(lookup.at)
    try {
      takeBudget(lookup)
      val read = HttpRead.json(http, url)((answered: OmdbWire.Answer[W]) => answer(url, answered)).toOptionOrThrow
      // An answer — this probe's, or a read in flight since before the pause — means the key works.
      refusals.set(0)
      pausedUntil.set(None)
      read
    } catch {
      case NonFatal(failure) if refusesKey(failure) => countRefusal(failure, lookup.at); throw failure
    } finally if probe then probing.set(false)
  }

  /** Whether this read is the probe of a key past its pause. Still paused, or past the pause with another read
   *  already probing: THROWS, failing fast without a call. */
  private def probeOrRefuse(now: Instant): Boolean = pausedUntil.get.exists { until =>
    if now.isBefore(until) || !probing.compareAndSet(false, true) then
      throw new KeyRefusedException(s"OMDb refused its key ${refusals.get} times in a row (spent quota or bad key); " +
        s"not asked again until $until${if now.isBefore(until) then "" else " and a probe has answered"}")
    true
  }

  /** Take one call of `ask`'s share of the day's budget; THROWS when it is spent. */
  private def takeBudget(lookup: Lookup): Unit =
    OMDbClient.refusal(budget.take(lookup.ask, lookup.at), lookup.ask, lookup.at).foreach[Unit](refused => throw refused)

  /** OMDb refused the key with `failure`. Its day's quota gone (its 401 or its "Request limit reached!" document):
   *  nobody in the fleet asks again until its day turns. A bad key ("Invalid API key!") is the pause's alone. */
  private def countRefusal(failure: Throwable, now: Instant): Unit = {
    if spentQuota(failure) then budget.markSpent(now)
    if refusals.incrementAndGet() >= RefusalsBeforePause then {
      pausedUntil.set(Some(now.plusMillis(RefusalPause.toMillis)))
      logger.error(s"OMDb refused its key ${refusals.get} times in a row — not asking it for ${RefusalPause.toMinutes} min " +
        s"(last: ${tools.RedactedUrl(Option(failure.getMessage).getOrElse(failure.toString)).linesIterator.nextOption().getOrElse("")})")
    }
  }

  /** Accept a candidate iff it is NOT contradicted (different director, or a
   *  year off by >1 with no exact title) AND a positive signal corroborates it:
   *  an exact normalised title, an overlapping director, or a matching year with
   *  a containing title. Mirrors the TMDB/Filmweb corroboration gate. */
  private def corroborated(c: Candidate, queryTitle: String, year: Option[Int], directors: Set[String]): Boolean = {
    val exact          = norm(c.title) == norm(queryTitle)
    val dirOverlap     = directorsOverlap(directors, c.directors)
    val dirContradicts = directors.nonEmpty && c.directors.nonEmpty && !dirOverlap
    val yearMatch      = YearWindow.agrees(year, c.year, YearTolerance) == YearAgreement.Agrees
    val titleContains  = TitleMatch.oneStartsWithTheOther(norm(queryTitle), norm(c.title))
    !dirContradicts && !(YearWindow.contradicts(year, c.year, YearTolerance) && !exact) &&
      (exact || dirOverlap || (yearMatch && titleContains))
  }

  private def titleUrl(title: String, year: Option[Int], key: String): String =
    s"$ApiBase?t=${enc(title)}&type=movie${year.map(y => s"&y=$y").getOrElse("")}&apikey=$key"
  private def searchUrl(title: String, year: Option[Int], key: String): String =
    s"$ApiBase?s=${enc(title)}&type=movie${year.map(y => s"&y=$y").getOrElse("")}&apikey=$key"
  private def idUrl(imdbId: ImdbId, key: String): String =
    s"$ApiBase?i=${enc(imdbId.value)}&tomatoes=true&apikey=$key"
  private def enc(s: String): String = URLEncoder.encode(s, StandardCharsets.UTF_8)
}

object OMDbClient {
  /** The distinct imdb ids a title-search answer lists. */
  private[enrichment] def searchedImdbIds(search: OmdbWire.Search): Seq[ImdbId] =
    search.hits.flatMap(_.imdbId).filter(_.value.startsWith("tt")).distinct

  /** The one candidate whose director corroborates `directors` in a year `year` does not contradict; accept ONLY
   *  then — the same "never guess among several" rule as `ImdbClient.soleDirectorMatch`. */
  private[enrichment] def soleCorroborated(candidates: Seq[Candidate], year: Option[Int], directors: Set[String]): Option[ImdbId] =
    candidates
      .filter(c => directorsOverlap(directors, c.directors) && !YearWindow.contradicts(year, c.year, YearTolerance))
      .map(_.imdbId).distinct match {
        case Seq(only) => Some(only)
        case _         => None
      }

  private val ApiBase       = "https://www.omdbapi.com/"
  private val MaxCandidates = 5
  private val YearTolerance = 1


  /** OMDb answers every query with HTTP 200 and says "none" inside the JSON:
   *  `{"Response":"False","Error":"Movie not found!"}`. Only the errors that mean
   *  "nothing matches" are an absence; any other error document — "Request limit
   *  reached!", "Invalid API key!", or one with no error at all — is a failed read. */
  private val NoneErrors: Set[String] = Set("Movie not found!", "Incorrect IMDb ID.", "Too many results.")

  /** Refusals of the key in a row before OMDb stops being asked, and for how long (see the class doc). */
  val RefusalsBeforePause: Int            = 5
  val RefusalPause:        FiniteDuration = 30.minutes

  /** A read failed because OMDb refused the KEY, not the request: HTTP 401 (OMDb's spent quota), its
   *  "Request limit reached!" / "Invalid API key!" documents, or a fallback chain's composite naming a 401
   *  from a leg (FallbackHttpFetch throws a plain RuntimeException carrying each leg's failure). */
  private[enrichment] def refusesKey(failure: Throwable): Boolean = failure match {
    case s: tools.HttpStatusException => s.code == 401
    case other =>
      val message = Option(other.getMessage).getOrElse("")
      message.contains("Request limit reached!") || message.contains("Invalid API key!") || message.contains("HTTP 401 for ")
  }

  /** A refusal that means the day's quota is spent rather than a bad key: OMDb's 401 (how it answers a spent quota) or its
   *  "Request limit reached!" document. "Invalid API key!" is not: no new day fixes that. */
  private[enrichment] def spentQuota(failure: Throwable): Boolean = refusesKey(failure) &&
    !Option(failure.getMessage).getOrElse("").contains("Invalid API key!")

  /** One `findImdbId`'s ask and the instant it began: the pause, the budget and a refusal's pause all read it, so a lookup
   *  straddling a day's turn is judged by one day. */
  private final case class Lookup(ask: OmdbAsk, at: Instant)

  /** A read not made because the key is paused — a failed read, as the refusals before it were. */
  final class KeyRefusedException(message: String) extends RuntimeException(message)

  /** A read not made because the fleet's OMDb budget has no permit for `ask` until `retryAt` ([[OmdbBudget]]): not a
   *  failure of OMDb, and never a "no such film". `retryAfter` is the wait from when it was refused. */
  final class BudgetSpentException(val ask: OmdbAsk, val retryAt: Instant, val retryAfter: FiniteDuration)
      extends RuntimeException(s"OMDb budget spent for $ask requests; ask again at $retryAt")

  /** What `permit`, taken for `ask` at `at`, refuses the read with: none when granted, else the wait until its retry. */
  private[enrichment] def refusal(permit: OmdbBudget.Permit, ask: OmdbAsk, at: Instant): Option[BudgetSpentException] = permit match {
    case OmdbBudget.Granted        => None
    case OmdbBudget.Spent(retryAt) =>
      Some(new BudgetSpentException(ask, retryAt, java.time.Duration.between(at, retryAt).toMillis.max(0L).millis))
  }

  private[enrichment] def answer[W](url: String, answered: OmdbWire.Answer[W]): ReadOutcome[W] =
    answered.envelope match {
      case OmdbWire.Envelope(Some("True"), _) => ReadOutcome.Answered(answered.body)
      case OmdbWire.Envelope(_, Some(error)) if NoneErrors.contains(error) => ReadOutcome.none(s"OMDb: $error")
      case OmdbWire.Envelope(_, error) =>
        ReadOutcome.unexpectedBody(url, s"OMDb error ${error.getOrElse("(none given)")}", answered.envelope.toString)
    }

  /** One OMDb film candidate — imdb id + (normalised-later) title, year, directors. */
  private[enrichment] case class Candidate(imdbId: ImdbId, title: String, year: Option[Int], directors: Set[String])

  /** Parse a `?t=` / `?i=` movie record into a Candidate; None unless OMDb said
   *  Response:"True" and carried a `tt…` id. */
  private[enrichment] def candidateFrom(js: JsValue): Option[Candidate] = candidateFrom(js.as[OmdbWire.Record])

  /** [[candidateFrom]] of a record already decoded. */
  private[enrichment] def candidateFrom(record: OmdbWire.Record): Option[Candidate] = {
    record.imdbId.filter(_ => record.response.contains("True")).filter(_.value.startsWith("tt")).map { id =>
      Candidate(
        imdbId    = id,
        title     = record.title.getOrElse(""),
        year      = record.year.flatMap(y => y.take(4).toIntOption),
        directors = parseDirectors(record.director))
    }
  }

  /** "Charlotte Wells" / "A, B" → Set; "N/A" / "" → empty. */
  private[enrichment] def parseDirectors(field: Option[String]): Set[String] =
    field.toSet.flatMap((s: String) => s.split(",").map(_.trim).filter(d => d.nonEmpty && d != "N/A"))

  /** Some director of ours naming some of OMDb's, per [[SamePerson]]. False when
   *  either side is empty — and the callers only call that a CONTRADICTION when
   *  both sides named somebody. */
  private[enrichment] def directorsOverlap(a: Set[String], b: Set[String]): Boolean =
    a.exists(x => b.exists(SamePerson(x, _)))

  private def norm(s: String): String =
    TextNormalization.deburr(s).toLowerCase(Locale.ROOT).filter(_.isLetterOrDigit)
}
