package services.titles.rules

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import tools.WireReads.lenient

/** One title rule as a stored record of the rules spells it ([[TitleRuleJson.encode]]), read apart from the rule: every
 *  field optional (absent, null or of another type is none, [[tools.WireReads]]); a value that is no object is no rule. */
final case class TitleRuleWire(id: Option[String], scope: Option[String], pattern: Option[String], replacement: Option[String],
                               all: Option[Boolean], rank: Option[Int], enabled: Option[Boolean], properName: Option[Boolean],
                               cinema: Option[String], tag: Option[String], countries: Option[Seq[String]])

object TitleRuleWire {
  private val fields: Reads[TitleRuleWire] = (lenient[String]("id") and lenient[String]("scope") and lenient[String]("pattern") and
    lenient[String]("replacement") and lenient[Boolean]("all") and lenient[Int]("rank") and lenient[Boolean]("enabled") and
    lenient[Boolean]("properName") and lenient[String]("cinema") and lenient[String]("tag") and
    lenient[Seq[String]]("countries"))(TitleRuleWire.apply)

  given Reads[TitleRuleWire] = Reads.JsObjectReads.andThen(fields)
}
