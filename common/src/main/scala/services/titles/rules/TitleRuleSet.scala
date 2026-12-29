package services.titles.rules

import models.Country


/** An immutable, compiled snapshot of all title rules, grouped by tier and
 *  pre-sorted so the hot normalisation path is a fold over a small list of
 *  pre-compiled regexes. Each `TitleNormalizer` holds one for good (its `rules`):
 *  a country's rule set is built once, from the checked-in table.
 *
 *  Tier composition:
 *  {{{
 *    apiQuery(t)    = structural(t)           // decoration + programme/access/event strips — EXTERNAL LOOKUPS ONLY
 *    canonical(t)   = canonicalRules(t.trim)  // Gwiezdne Wojny / & → i — IDENTITY + display
 *  }}}
 *  `canonical` deliberately does NOT apply `structural`: identity (`sanitize`)
 *  and display key a title by its OWN form, so a decoration/programme edition
 *  ("Top Gun / 40th Anniversary", "Kino bez barier: …") stays a separate row
 *  from the base film rather than folding into it. The structural strip survives
 *  only for the upstream-lookup tier (`apiQuery`); the `programmePrefix` rules in
 *  it additionally locate banner boundaries for display casing
 *  (`leadingBannerBoundary`).
 */
case class TitleRuleSet(rules: Seq[TitleRule], placeholders: Map[String, String] = TitleRulePlaceholders.all) {
  import RuleScope.*

  // Each raw rule paired with its placeholder-expanded form and whether a
  // `{{NAME}}` token survived expansion (an unknown placeholder or a cycle). An
  // unresolved rule is forced disabled so it's a genuine no-op in the fold — we
  // do NOT let a literal `{{NAME}}` reach the regex engine — and is reported by
  // `invalidRules` so the typo shows up in the editor.
  private val expansions: Seq[(TitleRule, TitleRule)] =
    if placeholders.isEmpty then rules.map(r => (r, r))
    else rules.map { raw =>
      val expandedPattern = PlaceholderExpander.expand(raw.pattern, placeholders)
      val unresolved      = PlaceholderExpander.containsToken(expandedPattern)
      (raw, raw.copy(pattern = expandedPattern, state = if unresolved then RuleState.Disabled else raw.state))
    }

  /** Rules with their `{{NAME}}` placeholder tokens expanded — what actually
   *  compiles and matches. Identity when there are no placeholders, so a set
   *  built without them behaves exactly as before. The raw `rules` (carrying the
   *  tokens) are preserved for storage and the editor; only the regex sees the
   *  expansion. */
  val effectiveRules: Seq[TitleRule] = expansions.map(_._2)

  private def ruleOrder(r: TitleRule): (Int, String) = (r.order, r.id)

  private def tier(scope: RuleScope): Seq[TitleRule] =
    effectiveRules.iterator.filter(_.scope == scope).toSeq.sortBy(ruleOrder)

  private val structuralRules = tier(GlobalStructural)
  private val canonicalRules  = tier(Canonical)
  private val spellingRules   = canonicalRules.filter(_.replacement.nonEmpty)
  private val properNameRules = canonicalRules.filter(_.writesProperName)
  private val perCinemaRules: Map[TitleRuleKey, Seq[TitleRule]] =
    effectiveRules.iterator.filter(_.scope == PerCinema).toSeq
      .groupBy(_.cinemaId.getOrElse(TitleRuleKey("")))
      .view.mapValues(_.sortBy(ruleOrder)).toMap

  private def fold(rs: Seq[TitleRule], in: String): String = rs.foldLeft(in)((s, r) => r(s))

  /** The ids of `rs` that CHANGE `in` as the tier folds it, in fold order — what the identity trace records a
   *  title took. Uncached: asked only when a trace is written, never on the pipeline's path. */
  private def fired(rs: Seq[TitleRule], in: String): Seq[String] =
    rs.foldLeft((in, Vector.empty[String])) { case ((acc, ids), r) => val next = r(acc); (next, if next != acc then ids :+ r.id else ids) }._2
  /** The [[perCinema]] rules that change `raw`. */
  def firedPerCinema(cinemaId: TitleRuleKey, raw: String): Seq[String] = perCinemaRules.get(cinemaId).fold(Seq.empty[String])(fired(_, raw))
  /** The [[canonical]] rules that change `t`. */
  def firedCanonical(t: String): Seq[String] = fired(canonicalRules, t.trim)
  /** The [[structural]] (search) rules that change `t`. */
  def firedSearch(t: String): Seq[String] = fired(structuralRules, t)

  // Per-title memo caches. These tier folds are pure functions over an IMMUTABLE
  // rule set, but the pipeline normalises the same ~1k corpus titles millions of
  // times (hydrate → merge → settle → display), and since ExtraTitleRules merged
  // into production the structural tier grew ~5× (≈36 → ≈180 rules), so each
  // uncached fold got proportionally heavier. Memoising collapses the work to one
  // fold per distinct (title) — caching keeps title normalisation off the
  // worker's CPU-credit budget and roughly halved the e2e corpus pipeline.
  //
  // Lifecycle is automatic: the caches live and die with this set, which is
  // immutable, so they always yield stable results, never staleness. Thread-safe
  // (a TitleNormalizer is shared across a wiring's threads) and BOUNDED
  // ([[TitleRuleSet.MemoEntries]]): a worker runs for days while the titles it
  // lists turn over weekly, and an unbounded memo kept every title ever listed.
  private val structuralCache      = tools.BoundedCache.ofSize(TitleRuleSet.MemoEntries).build[String, String]()
  private val canonicalCache       = tools.BoundedCache.ofSize(TitleRuleSet.MemoEntries).build[String, String]()
  private val spellingUnifiedCache = tools.BoundedCache.ofSize(TitleRuleSet.MemoEntries).build[String, String]()
  private val perCinemaCache       = tools.BoundedCache.ofSize(TitleRuleSet.MemoEntries).build[(TitleRuleKey, String), String]()
  private val programmePrefixCache = tools.BoundedCache.ofSize(TitleRuleSet.MemoEntries).build[String, Option[String]]()
  private val bannerBoundaryCache  = tools.BoundedCache.ofSize(TitleRuleSet.MemoEntries).build[String, Option[Int]]()
  private val queryCache           = tools.BoundedCache.ofSize(TitleRuleSet.MemoEntries).build[String, String]()

  /** `apiQuery` tier — the full decoration + programme/access/event strip, then
   *  trim. Folded in rule order (former Search strips are numbered to run before
   *  the former structural strips, preserving the legacy composition). */
  def structural(t: String): String =
    structuralCache.get(t, k => fold(structuralRules, k).trim)

  /** Alias of [[structural]]: the lookup tier's rules alone. */
  def search(t: String): String = structural(t)

  /** The LOOKUP QUERY (`TitleNormalizer.apiQuery`): the billing's work as the one billing parse reads it
   *  ([[services.titles.billing.BillingParse.work]]: a strand's, a programme's or a club's piece off, "Kino Konesera: Drugie
   *  życie" → "Drugie życie"), the lookup tier's rules folding what the parse does not read (format notes, events,
   *  accessibility tags, the banners no strand word names). The rules fold first, so a decoration they take off never
   *  hides the work's delimiter; when the parse then cuts a piece, they fold what is left once more. */
  def query(t: String): String = queryCache.get(t, k => {
    val folded = structural(k)
    val work   = services.titles.billing.BillingParse(folded).work
    if work == folded then folded else structural(work)
  })

  /** `canonical` fold used by `sanitize` / `preferredDisplay` — the
   *  cross-cinema spelling unifications (Gwiezdne Wojny prefix, & → i) over the
   *  trimmed title. Does NOT apply `structural`: decoration (anniversary /
   *  "- wersja X" / slash / Cykl / restored) is NOT part of a film's identity or
   *  displayed title — it only matters for external lookups (`searchTitle` /
   *  `apiQuery`). So two listings merge only when they resolve to the same key
   *  on their own. */
  def canonical(t: String): String =
    canonicalCache.get(t, k => fold(canonicalRules, k.trim))

  /** The REWRITING half of the canonical tier — the rules that replace one spelling of a
   *  film with another (" & " → " i ", a lower-cased franchise prefix) rather than
   *  deleting a decoration. That distinction is exactly `replacement.nonEmpty`, and it is
   *  the half a DISPLAY title may safely take.
   *
   *  The stripping half must not reach a display title. Those rules exist so a decorated
   *  scrape keys like the bare film — the Fellini retrospective's "Federico Fellini:" /
   *  "ciao a tutti!" family is the reason the tier is load-bearing at all — and a title
   *  made ENTIRELY of such a banner reduces to nothing: applying the whole tier to
   *  display renders "Federico Fellini: ciao a tutti!" as "" and renames its sibling
   *  "Federico Fellini: Ciao a tutti! - Wałkonie …" to plain "Wałkonie …", collapsing a
   *  deliberately separate programme row onto the base film's name. Measured, not
   *  supposed. Identity keeps the full fold; only display takes this subset. */
  def spellingUnified(t: String): String =
    spellingUnifiedCache.get(t, k => fold(spellingRules, k.trim))

  /** The canonical tier's PROPER-NAME rewrites alone ([[TitleRule.writesProperName]]): a broadcaster's banner under
   *  one of its short names spelled as the broadcaster files its records ("NT Live: Hamlet" → "National Theatre Live:
   *  Hamlet"). What an external search may ask besides the venue's spelling. Uncached: asked once per listing built. */
  def properNamed(t: String): String = fold(properNameRules, t.trim)

  /** Per-cinema raw → clean cleanup (the old per-client `cleanTitle`). Unknown
   *  cinema → identity. NO implicit trim — clients that trimmed carry an explicit
   *  trim rule, since some legacy clients (Helios, Cinema City, …) deliberately
   *  did NOT trim and preserved trailing whitespace. */
  def perCinema(cinemaId: TitleRuleKey, raw: String): String =
    perCinemaRules.get(cinemaId) match {
      // Most venues have no rules of their own, and folding none is the title itself: memoising
      // that kept one (venue, title) → title entry per listing for the process's life — 104,711
      // of them, ~8 MB, on the US worker's live heap (dump 2026-09-29).
      case None        => raw
      case Some(rules) => perCinemaCache.get((cinemaId, raw), k => fold(rules, k._2))
    }

  /** How many per-cinema folds are memoised — only venues WITH rules of their own may add one. */
  private[rules] def perCinemaCached: Long = { perCinemaCache.cleanUp(); perCinemaCache.estimatedSize() }

  /** The programme-prefix banner at the start of `title`, including the trailing
   *  ": " delimiter, when one of the `tag = "programmePrefix"` rules matches at
   *  the start. None otherwise. The tagged subset of [[leadingBannerBoundary]]. */
  def programmePrefix(title: String): Option[String] =
    programmePrefixCache.get(title, k =>
      structuralRules.iterator
        .filter(_.tag.contains("programmePrefix"))
        .flatMap(r => r.compiled.flatMap(_.findPrefixMatchOf(k)).map(_.matched.nn)) // `.nn`: a match's whole text is never null
        .find(_.nonEmpty))

  /** [[programmePrefix]], else the strand's banner the billing parse reads off the front ([[services.titles.billing.BillingParse.workStart]]):
   *  the programme a title bills, whether a rule or the parse knows it. */
  def programmeBanner(title: String): Option[String] =
    programmePrefix(title).orElse(services.titles.billing.BillingParse(title).workStart.map(title.substring(0, _)))

  /** The end offset of the longest leading banner on `title` matched by ANY
   *  enabled `^`-anchored rule in the lookup tier (programme prefixes, the Cykl
   *  banner, …). Drives [[services.titles.TitleNormalizer.recase]], which splits
   *  there and cases the banner and the film independently — generalising the
   *  old Rialto-only, single-prefix casing to every prefix rule. `None` when no
   *  prefix rule matches at the start. */
  def leadingBannerBoundary(title: String): Option[Int] =
    bannerBoundaryCache.get(title, k =>
      (structuralRules.iterator
        .filter(r => r.enabled && r.isPrefixAnchored)
        .flatMap(r => r.compiled.flatMap(_.findPrefixMatchOf(k)))
        .map(_.end) ++ services.titles.billing.BillingParse(k).workStart.iterator)
        .filter(_ > 0)
        .maxOption)

  /** Patterns that failed to compile OR carry an unresolved `{{NAME}}` token —
   *  surfaced to the editor so a typo can't silently no-op. Validity is judged on
   *  the EXPANDED pattern (a raw `{{SEP}}…` doesn't compile until its placeholder
   *  is substituted), but the RAW rule is returned so the editor shows the
   *  `{{SEP}}` the author typed. */
  def invalidRules: Seq[TitleRule] =
    expansions.collect {
      case (raw, effective)
        if !effective.patternValid || PlaceholderExpander.containsToken(effective.pattern) => raw
    }
}

object TitleRuleSet {

  /** How many distinct titles each title memo (here and in `TitleNormalizer`) holds at most. The
   *  whole Polish fixture corpus (1,129 films) lists 1,297 distinct raw titles, 1,138 once cleaned,
   *  each asked ~130 times a run (99.2% hits); the largest country's corpus is a few times that. 32k
   *  keeps weeks of turnover for the largest at a few MB per memo, so a title still listed is never
   *  evicted. */
  val MemoEntries: Long = 32_768

  /** The in-code rule set as it applies to ONE country — the full seed minus
   *  every rule that declares a different language's countries. Each process
   *  serves a single country (`KINOWO_COUNTRY`), so the filter happens once at
   *  load rather than per-call on the hot normalisation path. */
  def forCountry(country: Country): TitleRuleSet =
    TitleRuleSet((TitleRules.all ++ ExtraTitleRules.all).filter(_.appliesTo(country)))

  val empty: TitleRuleSet = TitleRuleSet(Nil)
}
