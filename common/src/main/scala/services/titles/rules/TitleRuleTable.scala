package services.titles.rules

import models.Country

/** Every title rule as one row of data (`title-rules.tsv`), read by the few mechanisms a row's KIND names:
 *
 *  - `banner` — a programme banner off the front of the lookup query, which the display also finds to case apart
 *    (`GlobalStructural`, tagged `programmePrefix`): "Klub Konesera: Ojczyzna" searches as "Ojczyzna";
 *  - `query` — a strip or rewrite of the lookup query only (`GlobalStructural`): the screening keeps its own row;
 *  - `key` — a fold of the merge key and the display spelling (`Canonical`): spellings of one film collapse into a row;
 *  - `name` — a `key` rewrite to a broadcaster's PROPER NAME ([[TitleRule.writesProperName]]);
 *  - `venue` — one venue's cleanup at ingest (`PerCinema`, the row's `cinema` the [[TitleRuleKey]]).
 *
 *  A row's rules fold in the order of the table: a tier (and each venue) folds its rows top to bottom. The table's
 *  `effect` and `season` columns describe a row (what it takes off, when its banner is billed) and change no fold: a
 *  seasonal row is in force all year, ready for the season's billings. One effect is also read as a fact: a
 *  [[RelayEffect]] row's banner bills an event-cinema relay ([[services.titles.RelayBanner]]), which the identity model
 *  reads as a fact. */
object TitleRuleTable {
  val Resource = "title-rules.tsv"

  /** What a row takes off or rewrites — the inventory's grouping (docs/investigations/2026-10-22-rule-consolidation.md). */
  val Effects: Set[String] =
    Set("banner", "audience", "event", "edition", "format", "festival", "retrospective", "relay", "rename", "venue", "junk")

  /** The effect of a row whose banner bills an event-cinema relay ([[services.titles.RelayBanner]]). */
  val RelayEffect = "relay"

  private val Season = """[a-z]{3}(?:-[a-z]{3})?""".r

  /** One row: its rule, what it takes off, the months its billing comes back in, and its examples — billings with what
   *  the row's tier makes of each (the lookup query, the merge-key fold, the proper name, the venue's cleanup;
   *  `TitleRuleExamplesSpec`, `TitleRuleMutationSpec`). */
  final case class Row(rule: TitleRule, effect: String, season: Option[String], seed: Boolean, examples: Seq[(String, String)])

  /** Lines `id kind cinema countries flags effect season pattern replacement note examples`, tab-separated; `#`
   *  comments and blank lines skipped. Flags: `all` (replace every match, not the first), `seed` (the frozen baseline
   *  [[TitleRules]] names). Anything malformed fails loudly: a typo must not drop a rule silently, and a row without an
   *  example is refused — what a row does is shown by one, and the mutation spec reads it. */
  def parse(lines: Iterator[String]): Seq[Row] =
    lines.zipWithIndex.filter { case (line, _) => line.trim.nonEmpty && !line.startsWith("#") }.zipWithIndex.map {
      case ((line, lineNo), position) => new TableLine(line, lineNo).row(position)
    }.toSeq

  /** One line of the table (`lineNo` from 0) read as a [[Row]], each cell's check a step of its own, in the order a
   *  malformed line is refused by. */
  private final class TableLine(line: String, lineNo: Int) {
    private def fail(why: String) = throw new IllegalArgumentException(s"$Resource:${lineNo + 1}: $why: '$line'")

    def row(position: Int): Row = {
      val cells = line.split("\t", -1).toSeq.padTo(11, "")
      if cells.size > 11 then fail("more than 11 columns")
      val Seq(id, kind, cinema, countries, flags, effect, season, pattern, replacement, note, examples) = cells: @unchecked
      if id.isEmpty || pattern.isEmpty then fail("no id or no pattern")
      val flagSet = flagsOf(flags)
      if !Effects(effect) then fail(s"unknown effect '$effect'")
      if season.nonEmpty && !Season.matches(season) then fail(s"season '$season' is not mmm or mmm-mmm")
      val scope = scopeOf(kind)
      if (kind == "venue") != cinema.nonEmpty then fail("a venue row names its cinema, and only a venue row does")
      val rule = TitleRule(id, scope, Option.when(cinema.nonEmpty)(TitleRuleKey(cinema)), pattern, replacement,
        reach = reachOf(flagSet),
        order = position, tag = Option.when(kind == "banner")("programmePrefix"), note = Option.when(note.nonEmpty)(note),
        countries = countriesOf(countries),
        writes = wordsOf(kind))
      Row(rule, effect, Option.when(season.nonEmpty)(season), flagSet("seed"), examplesOf(examples))
    }

    /** Every match for a row flagged `all`, else the first. */
    private def reachOf(flags: Set[String]): MatchReach = if flags("all") then MatchReach.EveryMatch else MatchReach.FirstMatch
    /** A `name` row's replacement is a proper name; every other kind's, one language's words. */
    private def wordsOf(kind: String): ReplacementWords = if kind == "name" then ReplacementWords.ProperName else ReplacementWords.LanguageWords

    private def flagsOf(flags: String): Set[String] = {
      val flagSet = flags.split(',').map(_.trim).filter(_.nonEmpty).toSet
      flagSet.diff(Set("all", "seed")).foreach[Unit](f => fail(s"unknown flag '$f'"))
      flagSet
    }

    private def scopeOf(kind: String): RuleScope = kind match {
      case "banner" | "query" => RuleScope.GlobalStructural
      case "key" | "name"     => RuleScope.Canonical
      case "venue"            => RuleScope.PerCinema
      case other              => fail(s"unknown kind '$other'")
    }

    private def countriesOf(countries: String): Option[Set[Country]] =
      Option.when(countries.nonEmpty)(countries.split(',').toSet.map(code => Country.byCode(code.trim).getOrElse(fail(s"unknown country '$code'"))))

    private def examplesOf(examples: String): Seq[(String, String)] = {
      if examples.isEmpty then fail("no examples: a row needs at least one [billing, reading] pair")
      val pairs = tools.JsonText.decoded[Seq[Seq[String]]](examples).getOrElse(fail("examples are not a JSON list of pairs")).map {
        case Seq(title, query) => title -> query
        case other             => fail(s"an example is a [billing, reading] pair, not $other")
      }
      if pairs.isEmpty then fail("no examples: a row needs at least one [billing, reading] pair")
      pairs
    }
  }

  lazy val rows: Seq[Row] = tools.ClasspathTable.read(Resource)(parse)

  /** Every rule of the table, in its order. */
  lazy val all: Seq[TitleRule] = rows.map(_.rule)
}
