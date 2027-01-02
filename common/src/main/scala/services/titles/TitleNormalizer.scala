package services.titles

import java.util.Locale
import java.util.concurrent.ConcurrentHashMap

import models.{Cinema, Country}
import services.titles.rules.{TitleRuleKey, TitleRuleSet}

/**
 * Title normalisation under ONE country's rule set.
 *
 * An INSTANCE, not a process-global, because the rule set is country-specific:
 * the canonical " & " → " i " unification is Polish ("i" = "and"), and applying
 * it to a German listing stored CinemaxX Würzburg's "Minions & Monster" as
 * "Minions i Monster" — a key no German cinema slot can ever produce. A process
 * serving several countries cannot pick one global set, and the thread-scoped
 * override that used to stand in for per-country scoping could never reach the
 * hot paths: a [[CacheKey]] normalises inside its own constructor, Mongo
 * change-stream callbacks run on driver threads, and the rating enrichers fan
 * out through `BoundedParallel`'s shared executor. Passing the normalizer as a
 * dependency is the only scoping that survives all three.
 *
 * The memo cache lives HERE rather than on the companion for the same reason:
 * keyed on the raw title alone, one shared cache would hand a German title the
 * key Poland's rules computed for it.
 *
 * Rule-INDEPENDENT helpers (Roman-numeral folding, script detection, the
 * well-formedness check) live on [[TitleText]] — they are pure string functions
 * that no country can disagree about.
 */
open class TitleNormalizer(val rules: TitleRuleSet, memoEntries: Long = TitleRuleSet.MemoEntries,
                      val facts: TitleFacts.Rules = TitleFacts.Rules.none,
                      /** The country [[TitleNormalizer.forCountry]] built it for: what a [[TitleNormalizer.Reader]] names its
                       *  readings by. Empty for one built any other way. */
                      val country: String = "") extends (String => String) with TitleForms {

  // Each public reading tells the reader set on the companion, when one is (a measurement's: never in a served process),
  // what it read: one volatile read a call otherwise.
  private inline def seen[A](inline method: String, inline args: Array[String])(inline read: A): A = {
    val out = read
    TitleNormalizer.reader.foreach(_.read(country, method, args, String.valueOf(out)))
    out
  }

  // The memos behind [[cinemaClean]] and [[listingTitle]], one entry per distinct title: BOUNDED,
  // because a worker runs for days and the titles it lists turn over weekly — unbounded, every title
  // ever listed stayed. See [[TitleRuleSet.MemoEntries]] for the size. The rule keys are one per
  // venue name, bounded by the roster.
  private val tidied       = tools.BoundedCache.ofSize(memoEntries).build[String, String]()
  private val factsPeeled  = tools.BoundedCache.ofSize(memoEntries).build[String, TitleFacts.Peeled]()
  private val formatPeeled = tools.BoundedCache.ofSize(memoEntries).build[String, FormatTags.Peeled]()
  private val ruleKeys     = new ConcurrentHashMap[String, TitleRuleKey]()

  /** Apply a cinema's per-cinema cleanup rules to a raw scraped title, after the
   *  shared tidy-up every scraped title needs (see [[TitleText.tidy]]) and the facts the country's venues bill in a
   *  title taken off it ([[TitleFacts]], [[titleFacts]]). */
  def cinemaClean(cinemaId: TitleRuleKey, raw: String): String =
    seen("cinemaClean", Array(cinemaId.value, raw))(rules.perCinema(cinemaId, peeledFacts(raw).title))

  /** `raw` tidied ([[TitleText.tidy]]) and its billed facts taken off ([[TitleFacts]]): the title before the venue's rules —
   *  what the identity model reads a listing's title as. */
  def factFree(raw: String): String = seen("factFree", Array(raw))(peeledFacts(raw).title)

  private def peeledFacts(raw: String): TitleFacts.Peeled = factsPeeled.get(raw, r => facts.peel(tidied.get(r, TitleText.tidy(_))))

  /** A venue's listed title as its slot carries it — [[cinemaClean]]ed by the venue's rules, its
   *  format tags peeled off (`FormatTags.extractFormatTags`) — with those tags.
   *
   *  Asked of every listing several times a scrape tick (the intake's slot count, the model's
   *  listing, the projection's fold), and the same titles at venue after venue: cleaned anew each
   *  time it was ~9% of a US convergence leg's CPU (JFR). So each step is memoised on exactly what
   *  it depends on — the tidy-up and the format strip on the TITLE (a venue without rules of its
   *  own folds nothing, `TitleRuleSet.perCinema`), the rule key on the venue's name — never on the
   *  (venue, title) pair, which would hold an entry per listing. */
  def listingTitle(cinema: Cinema, raw: String): (String, List[String]) =
    seen("listingTitle", Array(cinema.displayName, raw)) { val p = formatPeel(cinema, raw); (p.title, p.tokens) }

  /** The facts a venue's `raw` title bills, as this country reads them ([[TitleFacts.of]]): what its own words credit
   *  before the venue's rules, and the certificate and running time the format peel takes off after them. */
  def titleFacts(cinema: Cinema, raw: String): TitleFacts.Facts =
    seen("titleFacts", Array(cinema.displayName, raw))(TitleFacts.of(facts, peeledFacts(raw).facts, formatPeel(cinema, raw)))

  private def formatPeel(cinema: Cinema, raw: String): FormatTags.Peeled =
    formatPeeled.get(cinemaClean(ruleKeys.computeIfAbsent(cinema.displayName, TitleRuleKey.of(_)), raw), services.titles.billing.BillingParse(_).peeled)

  /** What the title rules did to a venue's `raw` title, as rule ids: the venue's own cleanup and the format
   *  tags it peeled (`format:<tag>`), then the canonical and search tiers over what that leaves (`title:<id>`).
   *  The identity trace's — uncached, and never asked on the pipeline's path. */
  def firedRules(cinema: Cinema, raw: String): Seq[String] = fired(cinema, raw, tiersOf)

  /** [[firedRules]] over one batch of listings: a new reader, which reads each cleaned title's canonical and search
   *  tiers once. Those see only the cleaned title, which the venues listing one film share, while a batch of traces
   *  asked them per listing (half the trace writer's CPU in a us re-resolve, JFR 2026-10-03). The venue's own cleanup
   *  stays per listing. */
  def firedRulesBatch(): FiredRulesBatch = new FiredRulesBatch

  /** One batch's [[firedRules]] ([[firedRulesBatch]]). Safe on any thread: a cleaned title raced for is read alike. */
  final class FiredRulesBatch {
    private val byClean = scala.collection.concurrent.TrieMap.empty[String, Seq[String]]
    def apply(cinema: Cinema, raw: String): Seq[String] = fired(cinema, raw, clean => byClean.getOrElseUpdate(clean, tiersOf(clean)))
    /** How many cleaned titles' tiers it has read. */
    private[services] def cleanTitlesRead: Int = byClean.size
  }

  /** The canonical and search tiers' rules fired on a cleaned title. */
  private def tiersOf(clean: String): Seq[String] = rules.firedCanonical(clean) ++ rules.firedSearch(recase(clean))

  private def fired(cinema: Cinema, raw: String, tiers: String => Seq[String]): Seq[String] =
    seen("firedRules", Array(cinema.displayName, raw)) {
      val key              = TitleRuleKey.of(cinema.displayName)
      val (clean, formats) = listingTitle(cinema, raw)
      (rules.firedPerCinema(key, peeledFacts(raw).title) ++ tiers(clean)).map("title:" + _).distinct ++ formats.map("format:" + _)
    }

  /** How many titles [[listingTitle]] holds cleaned: one per distinct title, however many venues list it. */
  private[services] def listingTitlesCached: Long = { formatPeeled.cleanUp(); formatPeeled.estimatedSize() }

  // ── Cinema-decoration stripping ────────────────────────────────────────────
  //
  // The patterns live in the `TitleRuleSet` (the title-rule table, title-rules.tsv).
  // The tiers:
  //   - `apiQuery` (GlobalStructural) — decoration strips (anniversary, restored,
  //     Cykl prefix, slash, language-version) PLUS programme prefixes /
  //     accessibility tags / "+ <event>" suffixes, for EXTERNAL LOOKUPS ONLY:
  //     "Kino bez barier: Freak Show (AD + CC + PJM)" → "Freak Show". It does NOT
  //     feed the merge key (see `sanitize` / `canonical`), so a decoration /
  //     programme edition keys by its own form and stays a separate row.
  //   - `canonical` (Canonical tier — NO structural) — cross-cinema spelling
  //     unifications (Gwiezdne Wojny / & → i) folded into the stable documentId.
  //
  // Display casing (`recase`) reuses the same tier's `^`-anchored rules to find
  // banner boundaries, but only re-cases — it never strips.

  /** The aggressive strip used by every external-API resolver: decoration plus
   *  programme prefix / accessibility tag / "+ <event>" suffix, so
   *  "Kino bez barier: Freak Show (AD + CC + PJM)" queries upstream as just
   *  "Freak Show". Identity (`sanitize`) does NOT apply these, so the decorated
   *  row stays its own card; this just finds the base film upstream.
   *
   *  NOTE: this is the literal query sent to TMDB / Filmweb / etc., and it stays
   *  in the ORIGINAL script — TMDB resolves Cyrillic titles fine via its
   *  alternative-title index, so romanizing here would replace an exact
   *  Ukrainian alt-title match with a transliteration upstream doesn't know.
   *  Cross-script folding of an UNresolved orphan onto its Latin sibling is done
   *  separately, on the canonicalizer's union key — see
   *  the since-deleted `FilmCanonicalizer.groupByFilm`'s search-title edge. */
  def apiQuery(display: String): String = seen("apiQuery", Array(display))(rules.query(display))

  /** `title` with a broadcaster's banner spelled by its proper name ([[services.titles.rules.TitleRuleSet.properNamed]]):
   *  "NT Live: Hamlet" → "National Theatre Live: Hamlet". A banner billing a season is named with the season off, as
   *  the canonical tier peels it first (`xtra-canonical-broadcast-season`): "RBO 26/27: Romeo & Juliet" → "Royal Ballet
   *  & Opera: Romeo & Juliet", which the proper-name rules alone never reach. Itself when no such banner opens or
   *  closes it. */
  def properNamed(title: String): String = seen("properNamed", Array(title)) {
    val named = rules.properNamed(title)
    if named != title.trim then named
    else seasonPeel.map(_(title.trim)).filter(_ != title.trim)
      .map(peeled => peeled -> rules.properNamed(peeled)).collect { case (peeled, proper) if proper != peeled => proper }
      .getOrElse(named)
  }
  /** The canonical tier's season peel ("<house> 26/27: <work>" → "<house>: <work>"), where the rules hold it. */
  private lazy val seasonPeel: Option[services.titles.rules.TitleRule] =
    rules.effectiveRules.find(_.id == TitleNormalizer.BroadcastSeasonRule)

  /** The external-search form of a title: `apiQuery` (decoration strip) over the
   *  banner-aware re-cased title, so the query a resolver sends is normalised
   *  regardless of how a cinema spelled it (ALL-CAPS, all-lower, mixed). A pure
   *  function of its input — no scrape-order dependence — and, applied to a row's
   *  canonical `cleanTitle`, it reproduces the cased query the per-client casing
   *  used to produce (now that cinema slots keep their raw spelling).
   *
   *  The format tags are peeled AGAIN at the end: the listing title peels only the tags at its
   *  end, so one a search strip exposes ("Diuna 2D dubbing - pokaz specjalny", "Straszny film
   *  napisy - Młodzieżowy Klub Filmowy") went into the query and found no film.
   *
   *  Lives here rather than on `MovieService` because it composes two of THIS
   *  instance's rules; a caller holding the normalizer should not have to route
   *  through the enrichment service to combine them. */
  def searchQuery(title: String): String =
    seen("searchQuery", Array(title))(services.titles.billing.BillingParse(apiQuery(recase(title))).formatless)

  /** Display-side casing applied to EVERY scraper's title at the scrape choke
   *  point (`MovieCache.recordCinemaScrape`). Banner-aware: when a leading
   *  banner rule matches (any programme prefix, the Cykl prefix, …), split at
   *  its boundary and case the banner and the film independently so the film
   *  keeps its own capital ("FILMOWY KLUB SENIORA: OJCZYZNA" → "Filmowy klub
   *  seniora: Ojczyzna"). A fully all-UPPERCASE or all-lowercase segment is
   *  sentence-cased; a partly-shouted segment has only its run(s) of 2+
   *  consecutive all-caps words down-cased ("FEDERICO FELLINI: Ciao a tutti!" →
   *  "Federico Fellini: Ciao a tutti!"), leaving lone acronyms ("UEFA") and the
   *  already-cased words alone (see `recaseShoutedRuns`). "Paris Saint-Germain",
   *  "Moulin Rouge!" are untouched.
   *
   *  IDENTITY-INVARIANT BY CONSTRUCTION: casing must never re-key a row, but
   *  `sanitize` is NOT perfectly casing-blind — the canonical strips include
   *  case-sensitive prefixes (e.g. "Gwiezdne Wojny: " matches that exact casing
   *  but not "GWIEZDNE WOJNY: "), so down-casing a shout COULD make it sanitize to
   *  a different key, scattering the row's merge and spinning the staging fold. So
   *  the re-cased form is only adopted when it sanitizes to the SAME key; otherwise
   *  the original casing is kept (the franchise-prefixed shout stays as scraped). */
  def recase(title: String): String = seen("recase", Array(title)) {
    val recased = rules.leadingBannerBoundary(title) match {
      case Some(n) => TitleText.caseSegment(title.substring(0, n)) +
                      TitleText.caseSegment(title.substring(n))
      case None    => TitleText.caseSegment(title)
    }
    // Fast path: the overwhelming majority of titles are already well-cased, so
    // recasing is a no-op — skip the (relatively costly) identity check entirely.
    // Only a title we actually re-cased pays for the `sanitize` round-trip guard.
    if recased == title then title
    else if sanitize(recased) == sanitize(title) then recased
    else title
  }

  /** When `title` opens with a recognised programme prefix (Kino bez barier,
   *  Filmowy Klub Seniora, …), return the matched prefix INCLUDING the trailing
   *  ": " delimiter, so a caller can split the prefix from the film title and
   *  case each half on its own. None when no programme prefix is present. */
  def programmePrefix(title: String): Option[String] = seen("programmePrefix", Array(title))(rules.programmeBanner(title))

  // Cross-cinema spelling unifications (Gwiezdne Wojny prefix, " & " → " i ")
  // over the trimmed title. Does NOT apply `searchTitle`/structural: decoration
  // (anniversary / wersja / slash / Cykl / restored) is NOT part of identity, so
  // a decoration edition keys by its own form and is NOT merged with the base
  // film. Used by `sanitize` (the documentId) and `preferredDisplay`.
  private def canonical(t: String): String = rules.canonical(t)

  // Memoised because `sanitize` is called per listing on every projection key, and the outer
  // NFD-normalise + deburr + Unicode `replaceAll` is not cheap (the inner `canonical` fold is cached
  // per `TitleRuleSet`). Keyed on the raw title alone, which is only safe because the cache belongs
  // to ONE rule set. Bounded like the memos above.
  private val sanitizeCache = tools.BoundedCache.ofSize(memoEntries).build[String, String]()

  // Canonicalise, but never all the way to NOTHING. The Canonical tier is a set of
  // `^`-anchored banner rules, and a cinema can list a film whose title is nothing BUT
  // the banner — Kino Muza's "Federico Fellini: ciao a tutti!" is a programme name that
  // is also the whole listing. That sanitized to "", so the film's identity became the
  // bare year: `_id = "|1957"`, with its screening row keyed `"|1957|krakow|Kino Agrafka"`
  // behind it. Identity is the one thing that cannot be empty — every wholly-banner film
  // in a given year lands on that same `_id` and the later write replaces the earlier one.
  // Falling back to the RAW title's key keeps the identity a pure function of what the
  // cinemas reported, and still deburrs/lower-cases/strips, so the case and punctuation
  // variants that should be one film remain one film.
  private val computeSanitize: java.util.function.Function[String, String] = title => {
    // Tidy FIRST: `strippedKey` drops punctuation, so an undecoded `&quot;` would
    // otherwise leave the bare letters "quot" welded into the key — which is how
    // one André Rieu broadcast ended up keyed `andrerieuquotniechzyjemaastrichtquot`
    // beside the four other rows for the same film.
    val tidied        = TitleText.tidy(title)
    val canonicalised = TitleText.strippedKey(canonical(tidied))
    if canonicalised.nonEmpty then canonicalised else TitleText.strippedKey(tidied)
  }

  /** Corpus-independent stable key — the collapse of `mergeKeyLookup`'s
   *  most-aggressive tier (punctuation stripped from `canonical`, by the
   *  Unicode-aware `TitleText.strippedKey` rather than that tier's ASCII-only
   *  `stripPunct`), applied unconditionally rather than gated on a sibling
   *  reducing to the same form. Used as the persistent documentId in `MovieRepository`/`MovieCache`
   *  so the cache key is stable across refresh ticks and write sites: every
   *  cinema-reported variant of the same film (Arabic/Roman, colon-or-not,
   *  &/i, "Gwiezdne Wojny:" prefix) lands on the same key without needing to
   *  see its sibling in the current corpus. Decoration (anniversary / wersja /
   *  slash / Cykl / restored) is deliberately NOT collapsed here — a decoration
   *  edition is a distinct identity and keeps its own key + card.
   *
   *  Unicode-aware on the strip step — preserves Cyrillic / Greek / CJK
   *  letters so non-Latin titles keep a non-empty key. Polish `ł` is folded
   *  to `l` so "Diabeł" and "Diabel" share a key (NFD doesn't decompose `ł`).
   *
   *  Per-script titles still get distinct keys (Latin vs Cyrillic translations
   *  of the same film stay as separate records). The imdbId re-merge step
   *  (later phase) folds those across scripts. */
  def sanitize(title: String): String = seen("sanitize", Array(title))(sanitizeCache.get(title, computeSanitize))

  /** [[sanitize]], as the function the film row's keys take (`models.CacheKey`, `models.StoredMovieRecord.keyFor`,
   *  `models.FilmId`): they sit with the row's other values below the title logic, so they name no normalizer, only
   *  the fold. */
  def apply(title: String): String = sanitize(title)

  /** The slot key for a cinema's report of a film under `title`. The ONE rule for
   *  deriving a cinema slot key, shared by the scrape ingest, the staging write,
   *  and detail enrichment, so the same (cinema, title) always lands on one slot. */
  def slotKey(cinema: models.Cinema, title: String): models.CinemaShowing =
    models.CinemaShowing(cinema, sanitize(title))

  // Group key for merging. Falls back to the plain Roman-numeral form when no
  // sibling title reduces to the same canonical.
  def mergeKey(title: String, allTitles: Iterable[String]): String =
    mergeKeyLookup(allTitles)(title)

  // Faster batch entry point: when caller has many titles to key, pre-compute
  // the canonical→count index once (O(N)) and then look up each title in O(1).
  // Caller iterates with `index(title)`. Equivalent semantics to `mergeKey`.
  //
  // Counts are keyed by *lower-cased* canonical so cross-cinema casing diffs
  // (e.g. Rialto's sentence-case "Top gun | 40 rocznica" alongside Helios's
  // "Top Gun 40th Anniversary") don't prevent a merge.
  def mergeKeyLookup(allTitles: Iterable[String]): String => String = {
    val lookup = mergeKeyIndex(allTitles)
    if TitleNormalizer.reader.isEmpty then lookup
    else { val all = allTitles.toArray; title => seen("mergeKey", title +: all)(lookup(title)) }
  }

  private def mergeKeyIndex(allTitles: Iterable[String]): String => String = {
    val romanized = allTitles.iterator.map(TitleText.normalize).toSet
    val canonicalCounts: Map[String, Int] =
      romanized.iterator.map(t => canonical(t).toLowerCase(Locale.ROOT)).toSeq
        .groupBy(identity).view.mapValues(_.size).toMap
    // Punctuation-stripped counts — for cases where two titles share words +
    // word order but differ only in : / - / whitespace. Built on top of
    // canonical so this also catches "Mandalorian & Grogu" ≡ "Mandalorian i
    // Grogu" when they additionally lose their colon.
    val puncStripCounts: Map[String, Int] =
      romanized.iterator.map(t => TitleText.stripPunct(canonical(t))).toSeq
        .groupBy(identity).view.mapValues(_.size).toMap
    title => {
      val r       = TitleText.normalize(title)
      val cLower  = canonical(r).toLowerCase(Locale.ROOT)
      val rLower  = r.toLowerCase(Locale.ROOT)
      val p       = TitleText.stripPunct(cLower)
      // Punctuation-strip is the widest collapse — check first. Only fires
      // when ≥2 distinct corpus titles reduce to the same form, so a lone
      // film never gets a key derived from punctuation it didn't share.
      if p.nonEmpty && puncStripCounts.getOrElse(p, 0) > 1 then p
      else if cLower != rLower && canonicalCounts.getOrElse(cLower, 0) > 1 then cLower
      else rLower
    }
  }

  // Among a group of titles that merge to one schedule, pick the display form —
  // spelling-unified, so " & " shows as " i " however the cinemas spelled it. That way
  // "Mandalorian i Grogu" wins over "Mandalorian & Grogu" even when no cinema shipped the
  // "i" form.
  //
  // The unification applies to a group of ONE as well. It used to be skipped there, on
  // the reasoning that a standalone name had not triggered a merge — but the pool size is
  // a property of who is asking, not of the film. The settle offers one variant (the
  // cinema's spelling) and got "Arnie & barney"; a hydrate offers two and got
  // "Arnie i barney". Neither is persisted, so the settle rewrote those rows after every
  // boot until the two agreed.
  //
  // The two halves of the canonical tier are applied on different terms, because they do
  // different things. A REWRITE (" & " → " i ") swaps one spelling of a film for another
  // and is safe on any group, merge or not. A STRIP (a franchise or banner prefix, a year
  // suffix) DELETES information, and only earns that when a merge actually happened — a
  // standalone "Gwiezdne Wojny: A New Hope" that no other spelling joined would otherwise
  // display as "A New Hope", losing the only name a cinema ever gave it.
  //
  // So: rewrites always, strips only for a genuine merge (the ladder branch below, which
  // is what a merged group has always done). Neither may empty a title outright, which the
  // banner strips do to a listing that is nothing BUT a banner.
  def preferredDisplay(titles: Iterable[String]): Option[String] = seen("preferredDisplay", titles.toArray) {
    val seq = titles.iterator.toSeq.distinct
    if seq.sizeIs <= 1 then seq.headOption.map(unifySpelling)
    else {
      // After canonical (decoration stripping, & → i, Gwiezdne Wojny: removed),
      // a merged group typically reduces to a single canonical form — return
      // it. If canonicals still differ, pick via `displayLadderKey` — a total,
      // CONTENT-deterministic ordering (no input-index), so the displayed title
      // never depends on the order the cinema spellings arrived in (the
      // whole-corpus snapshot flake). Cross-script identity is already settled
      // by the caller (`MovieRecord.displayTitle` picks the dominant `sanitize`
      // key before calling here), so this ladder only ranks same-identity
      // spellings of one film.
      val canonicals = seq.map(canonicalForDisplay).distinct
      if canonicals.sizeIs == 1 then canonicals.headOption
      else canonicals.sortBy(TitleText.displayLadderKey).headOption
    }
  }

  /** Full canonical fold for a MERGED group's display, never to nothing: a listing that is
   *  nothing but a banner ("Federico Fellini: ciao a tutti!") reduces to "" under the
   *  strips, which would leave a film with no name at all. Raw wins that argument. */
  private def canonicalForDisplay(t: String): String = {
    val folded = canonical(t)
    if folded.trim.nonEmpty then folded else t
  }

  /** The REWRITING half only — safe for a group of one, because it swaps a spelling rather
   *  than deleting a decoration. See [[services.titles.rules.TitleRuleSet.spellingUnified]]. */
  private def unifySpelling(t: String): String = {
    val unified = rules.spellingUnified(t)
    if unified.trim.nonEmpty then unified else t
  }

  /** The deterministic display-title ladder used by the live merge
   *  (`MovieRecord.displayTitle`): from the per-cinema cleaned spellings of one
   *  merged row, pick the form to show (no scrape-order dependence).
   *
   *   A. **Dominant identity** — group the spellings by `sanitize` key and take
   *      the key the most cinemas agree on (ties → lexicographically-smallest),
   *      dropping minority misspellings + cross-script variants.
   *   B. **TMDB Polish title** — when supplied and it shares that key and is
   *      `wellFormedTitle`, prefer it (canonical casing / diacritics / punct).
   *   C. **Cinema ladder** — otherwise pick among the dominant-identity
   *      spellings via `preferredDisplay`.
   *
   *  The winner is finally `recase`d. `fallback` is the anchor used when there
   *  are no spellings (a TMDB-only row in the live merge) and the last resort if
   *  the ladder empties; callers pass the row's clean key / search title. */
  def chooseDisplay(perCinemaTitles: Seq[String], fallback: String,
                    tmdbTitle: Option[String] = None, shownYear: Option[Int] = None): String = {
    // A card prints the row's year beside its title, so a trailing "(2023)" equal to that year
    // says it twice. It comes off EVERY candidate before the vote, so no tie-break can bring it
    // back ("The Ballad of Songbirds and Snakes (2023) (2023)"); a different year is the venue's
    // own information and stays.
    val withoutYear = (t: String) => TitleNormalizer.withoutTrailingYear(t, shownYear)
    seen("chooseDisplay", Array(fallback, tmdbTitle.getOrElse(""), tmdbTitle.fold("")(_ => "+"), shownYear.fold("")(_.toString)) ++ perCinemaTitles)(
      displayLadder(perCinemaTitles.map(withoutYear), withoutYear(fallback), tmdbTitle.map(withoutYear)))
  }

  private def displayLadder(perCinemaTitles: Seq[String], fallback: String, tmdbTitle: Option[String]): String = {
    val votePool    = if perCinemaTitles.nonEmpty then perCinemaTitles else Seq(fallback)
    val dominantKey = votePool.groupBy(sanitize).toSeq.minByOption { case (k, ts) => (-ts.size, k) }.fold(sanitize(fallback))(_._1)
    val chosen = tmdbTitle
      .filter(t => sanitize(t) == dominantKey && TitleText.wellFormedTitle(t))
      .getOrElse {
        // The fallback joins the pool only when NO cinema spelling survives the dominant-key
        // filter. It used to be appended unconditionally, and that made the answer depend on
        // WHO ASKED rather than on the film: `preferredDisplay` leaves a one-title group
        // alone but canonicalises a group of two, so a row with a single cinema spelling got
        // the raw title from the settle (pool = that spelling) and the canonicalised title
        // from a hydrate (pool = that spelling + the sanitized `_id` prefix). "Arnie &
        // barney" one way, "Arnie i barney" the other, neither persisted, so the settle
        // rewrote those rows after every boot. Dropping the synthetic member gives both
        // callers the same pool — the cinema spellings — and the same answer.
        val fromCinemas = perCinemaTitles.filter(t => sanitize(t) == dominantKey)
        val variants    = if fromCinemas.nonEmpty then fromCinemas
                          else Seq(fallback).filter(t => sanitize(t) == dominantKey)
        preferredDisplay(variants).getOrElse(fallback)
      }
    recase(chosen)
  }
}

/**
 * Per-country instances. The rule-INDEPENDENT half of normalisation — the pure
 * string functions no country's rule set can disagree about — is [[TitleText]].
 */
object TitleNormalizer {
  /** The canonical rule peeling a season off a house banner ([[TitleNormalizer.properNamed]] names the banner after it). */
  val BroadcastSeasonRule = "xtra-canonical-broadcast-season"

  private val TrailingBracketYear = """\s*[(\[](\d{4})[)\]]\s*$""".r

  /** `title` without a trailing bracketed year equal to `year` — never to nothing. */
  private[titles] def withoutTrailingYear(title: String, year: Option[Int]): String =
    year.fold(title) { y =>
      TrailingBracketYear.findFirstMatchIn(title)
        .filter(_.group(1).nn.toInt == y) // `.nn`: the year group is mandatory
        .map(m => title.substring(0, m.start).trim)
        .filter(_.nonEmpty)
        .getOrElse(title)
    }

  /** A NEW normalizer for `country`. A [[TitleRuleSet]] compiles ~180 regexes and
   *  builds its tier maps at construction, and every instance fills its own memo
   *  caches as it runs — so build one per composition root (or per long-lived
   *  component) and hold it; never call this per title. Deliberately not memoised
   *  here: a process-wide memo would be one set of caches every wiring and every
   *  spec in the JVM shares. */
  def forCountry(country: Country): TitleNormalizer =
    new TitleNormalizer(TitleRuleSet.forCountry(country), facts = TitleFacts.rulesFor(country), country = country.code)

  /** What a measurement learns of every title reading a process makes: the normaliser's country (empty unless
   *  [[forCountry]] built it), the public method read, its arguments (a venue by its display name) and what it read,
   *  rendered. `scripts/identity-measure --footprint` replays them under another commit's rules
   *  (`services.movies.NormalizerTrace`): a reading none of them changes moves no take. Called on the reading's thread. */
  trait Reader { def read(country: String, method: String, args: Array[String], out: String): Unit }
  private val current = new java.util.concurrent.atomic.AtomicReference[Option[Reader]](None)
  private[titles] def reader: Option[Reader] = current.get

  /** `body` with every normaliser's readings told to `r` — the process's, not one instance's: a tool sets it around a
   *  whole resolve, so a normaliser the code under it builds is heard too. One at a time. */
  def reading[A](r: Reader)(body: => A): A = {
    require(current.compareAndSet(None, Some(r)), "a title reader is already set")
    try body finally current.set(None)
  }
}
