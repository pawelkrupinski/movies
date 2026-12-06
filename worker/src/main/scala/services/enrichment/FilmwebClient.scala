package services.enrichment

import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import java.util.Locale

import play.api.libs.json.*
import services.titles.SamePerson
import services.titles.{TitleMatch, YearWindow}
import tools.{HttpFetch, HttpRead, ReadOutcome, SynopsisSimilarity, TextNormalization}

/**
 * Looks up Filmweb metadata (canonical page URL + 1–10 user rating) for a Polish
 * film title. Filmweb's public site is a SPA, but its mobile/JSON API is
 * reachable without auth at:
 *   - GET /api/v1/live/search?query=...   → list of (id, type, matchedTitle)
 *   - GET /api/v1/film/{id}/info          → { title, originalTitle, year }
 *   - GET /api/v1/film/{id}/preview       → { directors:[…], mainCast:[…] }
 *   - GET /api/v1/film/{id}/rating        → { rate, count, … }
 *
 * Matching is intentionally conservative (mirrors `MetacriticClient` /
 * `RottenTomatoesClient`): Filmweb's `live/search` is fuzzy and routinely
 * returns hits whose canonical title bears no resemblance to the query — id
 * 838929 is `matchedTitle`'d for "Wartość sentymentalna" but its /info `title`
 * is "It's About Time" (2015). Picking such a hit and pasting its URL silently
 * mis-labels the film. We:
 *
 *   1. Fetch `/info` for each search candidate.
 *   2. Accept a candidate only when its `title` OR `originalTitle` matches
 *      the query exactly (case-insensitive, trimmed) OR as a modifier-suffix
 *      ("Title - Re-Release", "Title: Restored").
 *   3. When the caller supplies directors AND the candidate has directors
 *      (fetched via `/preview`), require at least one overlap — disambiguates
 *      same-titled films across years (multiple "Belle"s, multiple "Loop"s).
 *   4. Year is a tie-breaker among accepted candidates, not a primary
 *      criterion. Returns None when no candidate clears the bar — callers
 *      MUST treat None as "no canonical URL" and never substitute a search
 *      URL (CLAUDE.md: "Never persist Metacritic or Rotten Tomatoes search
 *      URLs"; the same rationale applies to Filmweb).
 */
class FilmwebClient(http: HttpFetch) {
  import FilmwebClient._

  /** Best-effort lookup. Returns None when no candidate clears the title +
   *  optional director bar. `fallback` is tried only after the primary query
   *  fails — typically TMDB's `originalTitle` or `englishTitle` for non-Polish
   *  films whose cinema-reported title doesn't surface a Filmweb hit.
   *  `directors` is matched against `/preview` per candidate; pass the empty
   *  set to skip director verification (and the per-candidate /preview round-
   *  trip that goes with it).
   */
  def lookup(
    title:             String,
    year:              Option[Int]    = None,
    fallback:          Option[String] = None,
    directors:         Set[String]    = Set.empty,
    referenceSynopsis: Option[String] = None
  ): Option[FilmwebInfo] = {
    // Try the raw title first, then banner/cycle-stripped variants (so a title
    // polluted with a screening cycle — "Film | Poniedziałki z Konwickim: …" —
    // still surfaces the bare film), then the caller's fallback. `view` keeps it
    // lazy: an undecorated title yields no variants and costs no extra requests,
    // and the first query that resolves short-circuits the rest.
    val variants = searchQueryVariants(title)
    val effectiveFallback = fallback.filter(f => !f.equalsIgnoreCase(title) && !variants.exists(_.equalsIgnoreCase(f)))
    val queries = (title +: (variants ++ effectiveFallback.toSeq)).distinct
    // One attempt, one fetch memo (RatingSiteLadder). The query variants are
    // distinct but their SEARCH RESULTS routinely aren't — "Film | Cykl: X" and
    // the bare "Film" return the same top candidates — and every candidate costs
    // an `/info` plus, when directors are being verified, a `/preview`. Without
    // the memo each shared candidate is fetched once per variant. The fallback is
    // already one of the queries, so the ladder is given none of its own.
    //
    // Every query is also an ALIAS the row is known by, and the director+year
    // override corroborates against all of them, not just the one being searched.
    // "Cinema Italia Oggi: Miasta na równinie" is filed on Filmweb under the Italian
    // "Le città di pianura" — nothing in the Polish query shares a word with that, but
    // the row's own originalTitle (already in `queries` as the fallback) does.
    RatingSiteLadder.across(http, new FilmwebClient(_))(queries) { (attempt, query, _) =>
      attempt.lookupWithQuery(query, year, directors, referenceSynopsis, queries)
    }
  }

  // No blanket `Try` around this body: a failed read is not an answer of "Filmweb
  // doesn't have this film". Filmweb ANSWERING that — a 404 on a candidate's
  // /info, an empty search — still yields None through ReadOutcome; a block,
  // throttle or 5xx propagates so the caller retries instead of persisting the
  // miss (these link caches use UnresolvedPolicy.Remember, which would otherwise
  // store "no page for this film" for 24h off the back of an outage).
  private def lookupWithQuery(query: String, year: Option[Int], directors: Set[String], referenceSynopsis: Option[String], aliases: Seq[String]): Option[FilmwebInfo] = {
      val hits = search(query).take(MaxCandidates)
      // Step 1 (cheap): /info per candidate → title acceptance bar.
      val infoCandidates = hits.flatMap(h =>
        info(h.id).map(i => Candidate(h.id, h.kind, i.title, i.originalTitle, i.year, Set.empty, Seq.empty))
      )
      // Step 2 (only when caller wants director verification): /preview per
      // candidate. We fetch for ALL candidates, not just the title-accepted
      // ones, because a candidate whose Filmweb title is a transliteration of
      // the query ("Mavka. Spravzhnij mif" for "Mawka. Prawdziwy mit") fails
      // the title bar yet is confirmable by director+year — and that override
      // (in `pickBest`) needs the director data /preview carries.
      // `/preview` carries both directors AND genres; we fold both onto the
      // candidate in one shot so director-verification + genre extraction
      // share the same round-trip.
      val candidates = previewedWhenVerifying(infoCandidates, directors)
      pickBest(candidates, query, year, directors, referenceSynopsis, aliases).map(withPreviewIfBare).map { c =>
        FilmwebInfo(
          url           = models.FilmwebPages.url(c.id, c.kind, c.title, c.year),
          rating        = rating(c.id),
          genres        = c.genres,
          title         = Some(c.title),
          originalTitle = c.originalTitle,
          year          = c.year,
          directors     = c.directors.toSeq.sorted,
          plot          = c.plot
        )
      }
  }

  /** Every candidate `/preview`-enriched when the caller supplied directors to verify; else as they are. */
  private def previewedWhenVerifying(candidates: Seq[Candidate], directors: Set[String]): Seq[Candidate] =
    if (directors.isEmpty) candidates else candidates.map(withPreview)

  /** A winner-only /preview when director verification was skipped (caller didn't supply directors), so the Filmweb
   *  slot carries its full content (directors + genres + plot) — one extra round-trip, only on the winner. */
  private def withPreviewIfBare(picked: Candidate): Candidate = if (picked.bare) withPreview(picked) else picked

  /** `c` with the directors, genres and plot its `/preview` carries, when it answers. */
  private def withPreview(c: Candidate): Candidate =
    preview(c.id).fold(c)(p => c.copy(directors = p.directors, genres = p.genres, plot = p.plot))

  /** Returns search hits (id + kind) in the order Filmweb ranks them.
   *  Both `film` and `serial` types are kept — some content cinemas screen
   *  as a one-off feature is filed under `/serial/` on Filmweb (children's
   *  episodic shows shown as a single screening, e.g. "Kicia Kocia w
   *  podróży"). The shared `/api/v1/film/{id}/info`+`/rating` endpoints
   *  serve both, so downstream handling is uniform; only the canonical
   *  page URL prefix differs (`/film/` vs `/serial/`). */
  def search(title: String): Seq[SearchHit] =
    // Query Filmweb's fuzzy `live/search` with a case- AND diacritic-folded title
    // (`deburr` = TextNormalization.deburr + lowercase). The endpoint is itself
    // case/diacritic-insensitive — "slodkie zycie" and "Słodkie życie" both return
    // film 30940 — so this loses no matches, while making the request (hence the
    // recorded-fixture fingerprint) INDEPENDENT of the caller's exact spelling. That
    // decouples the rating query from the canonical title's casing, so a settle that
    // re-spells `minSpelling`→`displayTitle` no longer changes which fixture is hit.
    // A 404 here is Filmweb saying "nothing matches", which is the same answer as
    // an empty result list; anything else is a failed read and propagates.
    api(s"$ApiBase/live/search?query=${urlEncode(withinQueryLimit(deburr(title)))}") { (url, js) =>
      if ((js \ "searchHits").asOpt[JsArray].isDefined) ReadOutcome.Answered(searchHitsOf(js))
      else ReadOutcome.unexpectedBody(url, "no searchHits", js.toString)
    }.getOrElse(Seq.empty)

  def info(id: Int): Option[FilmInfo] =
    api(s"$ApiBase/film/$id/info")((_, js) => ReadOutcome.Answered(infoOf(js))).flatten

  def preview(id: Int): Option[FilmPreview] =
    api(s"$ApiBase/film/$id/preview")((_, js) => ReadOutcome.Answered(previewOf(js)))

  def rating(id: Int): Option[Double] =
    api(s"$ApiBase/film/$id/rating")((_, js) => ReadOutcome.Answered(ratingOf(js))).flatten

  /** One Filmweb API read. Filmweb answers an unknown film id with **204 and an empty
   *  body** (recorded), and an unknown path with 404: both are "no such film". Any other
   *  body must be a JSON object — these were parsed in `Try(...).toOption`, which read a
   *  Cloudflare page or an error document as "Filmweb has no such film / no rating". */
  private def api[A](url: String)(parse: (String, JsObject) => ReadOutcome[A]): Option[A] =
    HttpRead.text(http, url) { body =>
      if (body.isEmpty) ReadOutcome.none("Filmweb: no content for this id")
      else HttpRead.checkJsonObject(url, body)(parse(url, _))
    }.toOptionOrThrow

  /** Refresh just the rating for a stored canonical Filmweb URL. The URL ends
   *  in `-{id}` (or `-{id}/`); we parse the trailing id and hit only the
   *  rating endpoint — no search + info round-trips. Used by the hourly
   *  `FilmwebRatings` refresh, which has already paid for the URL discovery
   *  on first enrichment. Returns None when the URL doesn't look like a
   *  Filmweb canonical or the film has no rating; a failed read throws. */
  def ratingFor(url: String): Option[Double] =
    idFromUrl(url).flatMap(rating)

  /** Rebuild the FULL Filmweb metadata for a stored canonical URL — the
   *  resolution-cache HIT path, where only the URL survived (the search + pickBest
   *  ran on a prior enrichment). /info (title, originalTitle, year) + /preview
   *  (directors, genres, plot) + /rating, all keyed off the id parsed from the URL,
   *  so a cached hit still populates the same content slot a fresh `lookup` would. */
  def detailsFor(url: String): Option[FilmwebInfo] =
    idFromUrl(url).map { id =>
      val i = info(id)
      val p = preview(id)
      FilmwebInfo(
        url           = url,
        rating        = rating(id),
        genres        = p.map(_.genres).getOrElse(Seq.empty),
        title         = i.map(_.title),
        originalTitle = i.flatMap(_.originalTitle),
        year          = i.flatMap(_.year),
        directors     = p.map(_.directors.toSeq.sorted).getOrElse(Seq.empty),
        plot          = p.flatMap(_.plot)
      )
    }

  private def idFromUrl(url: String): Option[Int] = models.FilmwebPages.idOf(url)

  def parseSearch(body: String): Seq[SearchHit] = searchHitsOf(Json.parse(body))

  private def searchHitsOf(json: JsValue): Seq[SearchHit] =
    (json \ "searchHits").asOpt[JsArray].map(_.value).getOrElse(Nil).flatMap { js =>
      val kind = (js \ "type").asOpt[String]
      val id   = (js \ "id").asOpt[Int]
      for { k <- kind if k == "film" || k == "serial"; i <- id } yield SearchHit(i, k)
    }.toSeq

  def parseInfo(body: String): Option[FilmInfo] = infoOf(Json.parse(body))

  private def infoOf(json: JsValue): Option[FilmInfo] =
    (json \ "title").asOpt[String].map { t =>
      FilmInfo(
        title         = t,
        originalTitle = (json \ "originalTitle").asOpt[String].filter(_.nonEmpty),
        year          = (json \ "year").asOpt[Int]
      )
    }

  def parsePreview(body: String): FilmPreview = previewOf(Json.parse(body))

  private def previewOf(json: JsValue): FilmPreview = {
    val directors = (json \ "directors").asOpt[JsArray].map(_.value).getOrElse(Nil)
      .flatMap(j => (j \ "name").asOpt[String].filter(_.nonEmpty))
      .toSet
    // Filmweb's `genres` shape: [{id, name: {text}, nameKey}]. `name.text`
    // is the Polish display label ("Dramat", "Sci-Fi", "Biograficzny").
    val genres = (json \ "genres").asOpt[JsArray].map(_.value).getOrElse(Nil)
      .flatMap(j => (j \ "name" \ "text").asOpt[String].filter(_.nonEmpty))
      .map(models.GenreNames.canonical(_, Locale.forLanguageTag("pl")))
      .toSeq.distinct
    // Filmweb nests the Polish plot under `plot.synopsis` (alongside sourceType
    // + author). Feeds the synopsis tie-break in `pickBest` AND is stored on the
    // Filmweb slot as a Polish synopsis fallback for films TMDB/IMDb didn't cover.
    val plot = (json \ "plot" \ "synopsis").asOpt[String].filter(_.nonEmpty)
    FilmPreview(directors, genres, plot,
      runtime       = (json \ "duration").asOpt[Int].filter(_ > 0),
      countries     = (json \ "countries").asOpt[JsArray].map(_.value.toSeq).getOrElse(Nil).flatMap(c => (c \ "code").asOpt[String]).filter(_.nonEmpty),
      originalTitle = (json \ "originalTitle" \ "title").asOpt[String].filter(_.nonEmpty),
      year          = (json \ "year").asOpt[Int],
      entity        = (json \ "entityName").asOpt[String])
  }

  def parseRating(body: String): Option[Double] = ratingOf(Json.parse(body))

  private def ratingOf(json: JsValue): Option[Double] = (json \ "rate").asOpt[Double]

  /** Pick the best candidate from /info (+ optional /preview) data.
   *
   *  Title bar: candidate accepted iff its `title` or `originalTitle`
   *  exactly equals the query (case-insensitive, trimmed) OR is a
   *  modifier-suffix start (`Title - Re-Release`).
   *
   *  Director bar: applied only when BOTH sides have data — when the caller
   *  passed a non-empty `directors` set AND Filmweb has directors for the
   *  candidate. Otherwise we have nothing to compare and don't penalise.
   *  Names are compared diacritic-stripped + case-folded; substring match in
   *  either direction passes so the cinema reporting "M. Szumowska" still
   *  hits "Małgorzata Szumowska".
   *
   *  Director+year override: a candidate whose title does NOT match is still
   *  accepted when its director overlaps the caller's, its year is within ±1 of
   *  the caller's, and its title shares a distinctive word with SOME name the row
   *  is known by (`query` plus `aliases` — every query `lookup` will try, which
   *  includes the row's own original / English title). This recovers
   *  films Filmweb files under a transliterated/original title the cinema doesn't
   *  report ("Mavka. Spravzhnij mif" for "Mawka. Prawdziwy mit") without letting
   *  a director's SECOND film of the same year answer for the first — see
   *  [[matchesByDirectorAndYear]].
   *
   *  Year breaks ties among accepted candidates; a `referenceSynopsis` (the
   *  row's TMDB Polish blurb) breaks a remaining tie on plot closeness. When a tie
   *  remains AND there is neither a year nor a director to disambiguate, the
   *  candidate is DROPPED (None) rather than guessed — several unrelated films can
   *  share an exact title (three "Scarlet"s), and a wrong rating is worse than none.
   */
  def pickBest(
    candidates:        Seq[Candidate],
    query:             String,
    year:              Option[Int],
    directors:         Set[String],
    referenceSynopsis: Option[String] = None,
    aliases:           Seq[String]    = Nil
  ): Option[Candidate] = {
    if (candidates.isEmpty || query.trim.isEmpty) return None
    val knownAs = (query +: aliases).filter(_.trim.nonEmpty).distinct
    val directorAccepted = candidates.filter { c =>
      (matchesByTitle(c, query) && matchesByDirector(c, directors) && yearGateOk(c, query, year, directors)) ||
        matchesByDirectorAndYear(c, knownAs, year, directors)
    }
    // Prefer a `film` over a same-title `serial` BEFORE year-distance: a real
    // film and a TV series share many titles ("Ziemia obiecana" — Wajda's 1974
    // film + a 1975 series; "Beavis i Butt-Head"), and the year-closest hit was
    // often the series. A cinema is screening the film, so the film wins when one
    // clears the bar; a `serial` is still used when it's the only match (Polish
    // children's shows — Kicia Kocia, Basia, Pucio — are filed only as serials).
    def sortKey(c: Candidate): (Boolean, Int) =
      (c.kind != "film", year.flatMap(y => c.year.map(yy => math.abs(yy - y))).getOrElse(Int.MaxValue))
    val sorted = directorAccepted.sortBy(sortKey)
    // Among candidates TIED at the best (film-first, year-distance) key, the one
    // whose Filmweb `plot` is the confident closest match to the TMDB blurb wins;
    // with no reference, no plots, or no confident winner, the stable-sort head
    // (legacy behaviour) stands.
    sorted.headOption.flatMap { top =>
      val tied = sorted.takeWhile(c => sortKey(c) == sortKey(top))
      if (tied.lengthCompare(1) > 0) brokenTie(tied, referenceSynopsis, narrowed = year.nonEmpty || directors.nonEmpty)
      else Some(top)
    }
  }

  /** Several candidates tie at the best (film-first, year-distance) key. A confident synopsis match breaks the tie;
   *  otherwise, when the tie is not `narrowed` by a year or a director either, the pick is a coin-flip among
   *  same-title UNRELATED films (a 2012, a 2021 and Hosoda's 2025 are all exact "Scarlet") — DROP rather than guess:
   *  a wrong rating is worse than none, and the row heals once a year/director arrives (from the cinema or a TMDB
   *  resolution). A narrowed tie keeps its stable-sort head (legacy behaviour). */
  private def brokenTie(tied: Seq[Candidate], referenceSynopsis: Option[String], narrowed: Boolean): Option[Candidate] =
    referenceSynopsis
      .flatMap(ref => SynopsisSimilarity.confidentTieBreak(ref, tied.map(_.plot.getOrElse(""))))
      .map(tied)
      .orElse(Option.when(narrowed)(tied.head))

  private[enrichment] def matchesByTitle(c: Candidate, query: String): Boolean = {
    val normalizedQuery = TitleMatch.fold(query)
    val titles = c.titles.map(TitleMatch.fold)
    titles.exists(_ == normalizedQuery) || titles.exists(t => TitleMatch.isModifierSuffix(t, normalizedQuery))
  }

  private[enrichment] def matchesByDirector(c: Candidate, directors: Set[String]): Boolean =
    directors.isEmpty || c.directors.isEmpty || directorsOverlap(c.directors, directors)

  /** True iff `c`'s canonical title (or originalTitle) EQUALS the query — the
   *  strict half of [[matchesByTitle]], excluding the looser modifier-suffix
   *  branch. */
  private[enrichment] def matchesByExactTitle(c: Candidate, query: String): Boolean =
    c.titles.exists(TitleMatch.exact(_, query))

  /** False-positive guard for the no-director path. When neither the caller nor
   *  the merge gives us a director to disambiguate AND the row carries a year,
   *  an EXACT same-title candidate must sit within ±1 of that year — a large gap
   *  is the same-title-different-film collision signature (a yearless "Konwicki:
   *  Lawa (1989)" screening must not take the unrelated "Lawa"/orig "Lava" 2014;
   *  "Belle" 1973 must not answer a 2022 query). Exemptions, all already
   *  disambiguated by something other than the bare title+year:
   *    - the directors OVERLAP → director verification already named this film,
   *      so it decides and not this gate;
   *    - year is unknown → nothing to gate against (legacy first-hit behaviour);
   *    - the match is a modifier-suffix, not exact → a "Title - Re-Release"
   *      legitimately re-dates and must survive;
   *    - the candidate carries no year → can't be gated.
   *
   *  The first exemption used to read "the CALLER has directors", which stood
   *  the gate down without anything having been verified: [[matchesByDirector]]
   *  passes a candidate that lists NO director of its own, so between the two
   *  checks a caller-supplied director set meant the years were never compared
   *  at all. That is how Wanda Jakubowska's "Zaproszenie" (1986) came to store
   *  Olivia Wilde's 2026 film — 40 years apart, exact same title. */
  private[enrichment] def yearGateOk(c: Candidate, query: String, year: Option[Int], directors: Set[String]): Boolean =
    directorsOverlap(c.directors, directors) || year.isEmpty || !matchesByExactTitle(c, query) ||
      !YearWindow.contradicts(year, c.year, YearTolerance)

  /** Strict director+year override: accepts a candidate even when its title
   *  doesn't match, provided the caller supplied directors AND a year, the
   *  candidate carries directors that overlap, its year is within ±1 of the
   *  caller's, AND the two titles still share a distinctive word.
   *
   *  Director+year used to be the whole test, on the reasoning that both signals
   *  together are precise. They aren't when a director releases TWICE in a year:
   *  Jan Sobierajski's "Mistyczka" (2026) took his "Maryja. Matka Papieża" (2026),
   *  and the row then served that film's original title, ratings and IMDb id.
   *  Year and director pick the candidate; the title has to corroborate it —
   *  loosely, since the override exists for titles Filmweb romanises
   *  ("Mavka. Spravzhnij mif" for "Mawka. Prawdziwy mit"), so one character of
   *  disagreement inside a word still counts. And against every name the row is
   *  known by, not just the query being searched: "Cinema Italia Oggi: Miasta na
   *  równinie" is filed under "Le città di pianura", which its own TMDB original
   *  title — already among the queries — names exactly. See
   *  [[TitleMatch.sharesDistinctiveToken]], which answers the same question for
   *  TMDB's director-walk. */
  private[enrichment] def matchesByDirectorAndYear(c: Candidate, knownAs: Seq[String], year: Option[Int], directors: Set[String]): Boolean =
    directors.nonEmpty && c.directors.nonEmpty &&
      YearWindow.agrees(year, c.year, YearTolerance).contains(true) &&
      directorsOverlap(c.directors, directors) &&
      TitleMatch.sharesDistinctiveToken(
        knownAs, c.titles, deburr, maxTokenEdits = 1)

  /** Some caller director naming some Filmweb director, per [[SamePerson]] — so
   *  "M. Szumowska" meets "Małgorzata Szumowska" and TMDB's surname-first "Enyedi
   *  Ildikó" meets Filmweb's "Ildikó Enyedi". False when either side is empty:
   *  each caller decides for itself whether an empty side abstains. */
  private def directorsOverlap(filmwebDirectors: Set[String], callerDirectors: Set[String]): Boolean =
    callerDirectors.exists(d => filmwebDirectors.exists(SamePerson(d, _)))
}

object FilmwebClient {
  private val ApiBase        = "https://www.filmweb.pl/api/v1"
  private val MaxCandidates  = 5
  /** How far a candidate's year may sit from the caller's and still be the same
   *  film: Filmweb dates by Polish premiere, which can trail the origin year. */
  private val YearTolerance  = 1

  /** /info response — canonical title + optional originalTitle + year. */
  case class FilmInfo(title: String, originalTitle: Option[String], year: Option[Int])

  /** /preview response — director names + Polish genre labels + the Polish
   *  plot blurb (`plot.synopsis`). `plot` feeds the synopsis tie-break in
   *  [[FilmwebClient.pickBest]] and is stored on the Filmweb slot as a Polish
   *  synopsis fallback. Other /preview fields (cast, duration, countries) are
   *  present in the JSON but unused. */
  case class FilmPreview(directors: Set[String], genres: Seq[String] = Seq.empty, plot: Option[String] = None,
                         runtime: Option[Int] = None, countries: Seq[String] = Nil, originalTitle: Option[String] = None,
                         year: Option[Int] = None, entity: Option[String] = None)

  /** Resolved Filmweb metadata for a film — the Filmweb counterpart of a TMDB /
   *  IMDb content slot. Canonical URL + optional 1–10 user rating + Polish genre
   *  labels, plus the winner's `/info` + `/preview` content: canonical `title`,
   *  `originalTitle`, `year`, `directors`, and the Polish `plot`. The extra fields
   *  are empty when Filmweb didn't return them; callers persist whatever is present
   *  onto the Filmweb `SourceData` slot so it can back the display fields and drive
   *  re-resolution when TMDB/IMDb are absent. */
  case class FilmwebInfo(
    url:           String,
    rating:        Option[Double],
    genres:        Seq[String]    = Seq.empty,
    title:         Option[String] = None,
    originalTitle: Option[String] = None,
    year:          Option[Int]    = None,
    directors:     Seq[String]    = Seq.empty,
    plot:          Option[String] = None
  )

  /** One search hit — id + Filmweb's content-type tag (`film` or `serial`).
   *  The same `/api/v1/film/{id}/info` and `/rating` endpoints serve both,
   *  so the type only matters when building the canonical page URL. */
  case class SearchHit(id: Int, kind: String)

  /** One candidate distilled from /info + (optionally) /preview. `kind`
   *  is the `film`/`serial` tag from `SearchHit`. `directors` is empty
   *  when the caller didn't ask for verification — we then skip the
   *  /preview HTTP entirely. */
  case class Candidate(
    id:            Int,
    kind:          String,
    title:         String,
    originalTitle: Option[String],
    year:          Option[Int],
    directors:     Set[String],
    genres:        Seq[String] = Seq.empty,
    // Polish plot blurb from /preview, present only on candidates whose
    // /preview was fetched (the director-verification path). Feeds the synopsis
    // tie-break in `pickBest`; empty otherwise (then the tie-break no-ops).
    plot:          Option[String] = None
  ) {
    /** Every title Filmweb knows this candidate by: its Polish title, then its original. */
    def titles: Seq[String] = title +: originalTitle.toSeq

    /** Whether no `/preview` content (directors, genres, plot) is on it yet. */
    def bare: Boolean = directors.isEmpty && genres.isEmpty && plot.isEmpty
  }

  /** The year a canonical Filmweb URL names, when it carries one:
   *  `/film/Zaproszenie-2026-10109168` → 2026, `/film/Lalka-1174` → None.
   *  Filmweb writes the film's own year into the path, so a STORED url can be
   *  checked against the row it sits on without fetching anything — see
   *  `FilmwebRatings`. */
  def yearInUrl(url: String): Option[Int] =
    UrlYearPat.findFirstMatchIn(url).map(_.group(1).toInt)

  private val UrlYearPat = """-(\d{4})-\d+/?$""".r

  private def urlEncode(s: String): String = URLEncoder.encode(s, StandardCharsets.UTF_8)

  /** The longest `live/search` query Filmweb accepts: 120 characters answer, 121 or more answer HTTP 400 (probed
   *  2026-12-06). An event title past it ("Female Landscape: Krwawa hrabina (po filmie spotkanie z ...)") failed
   *  every rating fetch, so its film never had a Filmweb rating run. */
  private val MaxQueryLength = 120

  /** `query` cut to the whole words that fit in [[MaxQueryLength]]: the film's name leads an event title, and the
   *  pick still checks title, year and director, so a cut tail costs no wrong match. */
  private def withinQueryLimit(query: String): String =
    if (query.length <= MaxQueryLength) query
    else {
      val head      = query.take(MaxQueryLength + 1)
      val lastSpace = head.lastIndexOf(' ')
      (if (lastSpace > 0) head.take(lastSpace) else query.take(MaxQueryLength)).trim
    }

  /** A sequel number after a title word and its period ("skarpetek 4. Do roboty"), not an edition ordinal ("| 26. Festiwal"). */
  private val NumberedSubtitle = """(?<=\p{L}\s)(\d{1,2})\.\s+(?=\p{Lu})""".r

  /** Extra search queries to try when the raw title carries a screening-cycle or
   *  festival banner the bare film title doesn't. Splits on `|` (each segment is
   *  a candidate title) and strips trailing parentheticals. Returns ONLY the
   *  variants that differ from the raw title — an undecorated title yields an
   *  empty sequence, so the common path costs no extra Filmweb requests. */
  def searchQueryVariants(title: String): Seq[String] = {
    val trimmed = title.trim
    val noParen = trimmed.replaceAll("\\s*\\([^)]*\\)", "").trim
    val pipeSegments = trimmed.split("\\|").iterator.map(_.trim).filter(_.nonEmpty).toSeq
    // Filmweb's search tokenises "4." and "4:" apart: "…skarpetek 4. Do roboty!" finds only users, while
    // the film is filed as "…skarpetek 4: Do roboty!". A variant only adds a query: the pick still needs the
    // title, year and director checks.
    val colonSubtitle = NumberedSubtitle.replaceAllIn(trimmed, "$1: ")
    (pipeSegments :+ noParen :+ colonSubtitle).map(_.trim).filter(_.nonEmpty).distinct.filterNot(_.equalsIgnoreCase(trimmed))
  }

  /** Lower-case + strip diacritics for fuzzy director comparison. Cinemas
   *  sometimes drop diacritics ("Malgorzata Szumowska"); Filmweb keeps them
   *  ("Małgorzata Szumowska"). Normalising both sides catches that case. */
  private def deburr(s: String): String = TextNormalization.deburr(s).toLowerCase(Locale.ROOT).trim
}
