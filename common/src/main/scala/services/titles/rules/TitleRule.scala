package services.titles.rules

import scala.util.matching.Regex

import models.Country

/** One editable regex-replace step in the title-normalisation pipeline.
 *
 *  The full set of these is one row each of the title-rule table ([[TitleRuleTable]], `title-rules.tsv`): every
 *  prefix/suffix/canonicalisation the app strips, the frozen baseline ([[TitleRules]]) among them. Loaded from the
 *  classpath at class-init; there is no collection.
 *
 *  `replacement` follows `scala.util.matching.Regex` replacement semantics: `""`
 *  is a pure strip, and `$1`/`$2` reference capture groups. A literal `$` or `\`
 *  in the replacement must be escaped — surfaced as guidance in the editor. */
case class TitleRule(
  id:          String,
  scope:       RuleScope,
  // Some(cinemaId) iff scope == PerCinema; None for the global tiers.
  cinemaId:    Option[TitleRuleKey],
  pattern:     String,
  replacement: String,
  // Every match (replaceAllIn, the table's `all` flag) or the first (replaceFirstIn).
  reach:       MatchReach,
  // Application order within a scope. Lower runs first; ties broken by id. A table row's is its place in the table.
  order:       Int,
  state:       RuleState      = RuleState.Enabled,
  // Optional semantic label. The programme-prefix rule carries
  // tag = Some("programmePrefix") so `TitleNormalizer.programmePrefix` can find
  // it to EXTRACT (not strip) the matched banner for separate-row casing.
  tag:         Option[String] = None,
  note:        Option[String] = None,
  // Countries whose corpus this rule applies to. `None` — the default — means
  // every country, which is right for language-neutral rules (format tags,
  // 4K-restored suffixes, punctuation). A rule that rewrites words MUST name its
  // languages: the canonical " & " → " i " unification is Polish, and applying it
  // everywhere spelled a German film "Minions i Monster" and keyed it
  // `minionsimonster` — a key no German cinema slot can ever produce, so every
  // settle re-canonicalised the row.
  countries:   Option[Set[Country]] = None,
  // ProperName when the words `replacement` writes are a PROPER NAME every country's cinemas bill alike — a
  // broadcaster's banner ("Royal Ballet & Opera", "National Theatre Live") — rather than words of one language.
  // Such a rewrite is as language-neutral as a strip, so it may stay unscoped (see [[countryScopeValid]]).
  writes:      ReplacementWords = ReplacementWords.LanguageWords
) {
  /** Does it rewrite every match, not only the first? */
  def applyAll: Boolean = reach == MatchReach.EveryMatch
  /** Is it in force at all ([[RuleState]])? */
  def enabled: Boolean = state == RuleState.Enabled
  /** Does its replacement write a broadcaster's proper name rather than one language's words? */
  def writesProperName: Boolean = writes == ReplacementWords.ProperName

  /** True when this rule is in force for the country a process serves. A rule
   *  with no declared countries applies everywhere. */
  def appliesTo(country: Country): Boolean = countries.forall(_.contains(country))

  // Compiled once per rule. An invalid pattern (e.g. a half-typed regex from the
  // editor) is caught here and the rule becomes a no-op rather than throwing
  // inside the hot normalisation path and taking down every scrape.
  val compiled: Option[Regex] =
    try Some(new Regex(pattern)) catch { case _: java.util.regex.PatternSyntaxException => None }

  val patternValid: Boolean = compiled.isDefined

  /** True when this rule WRITES words rather than only deleting text. A strip
   *  (empty replacement) or a pure capture-group reshuffle ("$1") is
   *  language-neutral: it can't invent a word that belongs to one language. A
   *  replacement carrying a letter can, and is therefore language-specific. */
  val rewritesWords: Boolean = replacement.exists(_.isLetter)

  /** True unless this is a CANONICAL word rewrite that forgot to name its
   *  countries — the shape that reaches every country's corpus and rewrites
   *  titles in a language they don't speak.
   *
   *  Twice now an unscoped Polish rewrite has leaked: `" & " → " i "` spelled a
   *  German film "Minions i Monster", and `^The Mandalorian and Grogu$` →
   *  "Mandalorian i Grogu" pinned the Berlin row to the Polish key
   *  `mandalorianigrogu`. Both were Canonical, and that is not a coincidence: the
   *  Canonical tier writes the `sanitize` MERGE KEY, so a foreign-language
   *  rewrite pins the row to a key no local cinema slot can ever produce — and
   *  since every re-key path runs through the same `sanitize`, nothing can
   *  rescue it. The damage is structural and self-perpetuating.
   *
   *  Deliberately NOT extended to the other tiers:
   *    - `GlobalStructural` shapes the TMDB SEARCH string. A bad rewrite there
   *      degrades one lookup and is retried on the next resolve — it never pins
   *      an identity. It also legitimately carries letters in language-neutral
   *      format rewrites (`(\d+)D` → `"$1 D"`, "Avatar 3D" → "Avatar 3 D"), so
   *      guarding it would disable real rules for no safety gain.
   *    - `PerCinema` is already bound by `cinemaId` to one venue in one country.
   *
   *  `countries = None` meaning "everywhere" stays the right default for the
   *  format-tag and bracketed-year strips that are most of the ~227 rules; only
   *  the one genuinely dangerous shape has to declare. */
  val countryScopeValid: Boolean =
    !rewritesWords || writesProperName || countries.nonEmpty || scope != RuleScope.Canonical

  /** True when the pattern is anchored to the START of the title (a `^`, after an
   *  optional leading inline-flag group like `(?i)`) — i.e. a prefix/banner rule
   *  such as the programme prefixes or the Cykl banner, as opposed to a `$`-anchored
   *  suffix strip. Drives `TitleRuleSet.leadingBannerBoundary` (display casing). */
  val isPrefixAnchored: Boolean =
    pattern.replaceFirst("""^\(\?[a-zA-Z]+\)""", "").startsWith("^")

  /** Apply this rule to `in`. No-op when disabled, when the pattern didn't
   *  compile, or when [[countryScopeValid]] is false — an unscoped Canonical word
   *  rewrite is inert EVERYWHERE rather than wrong everywhere, which is the
   *  fail-safe direction and the same degradation a malformed pattern gets. Code
   *  rules can't reach this (a spec fails the build); it exists for a rule typed
   *  into the admin editor, which no compiler sees.
   *
   *  The replace itself is also guarded: a `replacement` carrying a bare `$` or a
   *  trailing `\` is, to Java's `Matcher`, an illegal group reference and throws
   *  `IllegalArgumentException` (or `IndexOutOfBoundsException` for a `$N` past the
   *  group count). A malformed editor-entered replacement must degrade to a no-op,
   *  same as a malformed pattern — never throw inside the hot normalisation path
   *  or the admin "affected" preview (Sentry KINOWO-Y).
   *
   *  A rule never leaves a title that was more than a function word as nothing but one ([[TitleRule.leavesAFunctionWord]]):
   *  "The Preview" is a film, and a preview-suffix strip searched it as "The". */
  def apply(in: String): String = compiled match {
    case Some(re) if enabled && countryScopeValid =>
      try {
        val out = if applyAll then re.replaceAllIn(in, replacement) else re.replaceFirstIn(in, replacement)
        if TitleRule.leavesAFunctionWord(in, out) then in else out
      } catch { case _: IllegalArgumentException | _: IndexOutOfBoundsException => in }
    case _ => in
  }
}

/** How many of its pattern's matches a [[TitleRule]] rewrites: every one, or the first. */
enum MatchReach derives CanEqual {
  case EveryMatch, FirstMatch
}

/** Whether a [[TitleRule]] is in force: every table row is; a row whose `{{NAME}}` placeholder no expansion resolves is
 *  switched off ([[TitleRuleSet]]). */
enum RuleState derives CanEqual {
  case Enabled, Disabled
}

/** What a [[TitleRule]]'s replacement writes: one language's words, or a PROPER NAME every country bills alike. */
enum ReplacementWords derives CanEqual {
  case LanguageWords, ProperName
}

object TitleRule {

  /** The words no title is made of alone — the articles a title leads with ([[services.titles.TitleText.Articles]])
   *  and the short conjunctions and prepositions of the languages venues bill in. */
  private val FunctionWords: Set[String] = services.titles.TitleText.Articles ++
    Set("and", "of", "in", "on", "to", "und", "von", "im", "y", "de", "en", "i", "w", "z", "na")

  /** Did a rule turn `in` into nothing but a function word it was more than? */
  def leavesAFunctionWord(in: String, out: String): Boolean = {
    val left = out.trim.toLowerCase(java.util.Locale.ROOT)
    FunctionWords(left) && in.trim.toLowerCase(java.util.Locale.ROOT) != left
  }
}
