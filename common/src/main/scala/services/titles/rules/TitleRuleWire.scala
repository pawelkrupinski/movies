package services.titles.rules

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import tools.WireReads.lenient

/** One title rule as a stored record of the rules spells it ([[TitleRuleJson.encode]]), read apart from the rule: every
 *  field optional (absent, null or of another type is none, [[tools.WireReads]]), the flags `all`, `enabled` and
 *  `properName` read as the cases they name; a value that is no object is no rule. */
final case class TitleRuleWire(id: Option[String], scope: Option[String], pattern: Option[String], replacement: Option[String],
                               reach: Option[MatchReach], rank: Option[Int], state: Option[RuleState], writes: Option[ReplacementWords],
                               cinema: Option[String], tag: Option[String], countries: Option[Seq[String]])

object TitleRuleWire {
  /** The flag `field` as the case it names: `set` when true, `unset` when false. */
  private def flag[A](field: String, set: A, unset: A): Reads[Option[A]] = lenient[Boolean](field).map(_.map(if _ then set else unset))

  private val fields: Reads[TitleRuleWire] = (lenient[String]("id") and lenient[String]("scope") and lenient[String]("pattern") and
    lenient[String]("replacement") and flag("all", MatchReach.EveryMatch, MatchReach.FirstMatch) and lenient[Int]("rank") and
    flag("enabled", RuleState.Enabled, RuleState.Disabled) and flag("properName", ReplacementWords.ProperName, ReplacementWords.LanguageWords) and lenient[String]("cinema") and lenient[String]("tag") and
    lenient[Seq[String]]("countries"))(TitleRuleWire.apply)

  given Reads[TitleRuleWire] = Reads.JsObjectReads.andThen(fields)
}
