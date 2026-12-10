package services.titles.rules

import models.Country
import play.api.libs.json.{JsArray, JsObject, JsString, Json}

/** One title rule as a stored record of the rules spells it (`services.identity.TitleRuleRecord`): its fields by name,
 *  its rank in place of its order, and its reach, state and replacement words as the flags `all`, `enabled` and
 *  `properName`. */
object TitleRuleJson {

  def encode(rule: TitleRule, rank: Int): JsObject = JsObject(Seq(
    "id" -> JsString(rule.id), "scope" -> JsString(rule.scope.name), "pattern" -> JsString(rule.pattern),
    "replacement" -> JsString(rule.replacement), "all" -> Json.toJson(rule.applyAll), "rank" -> Json.toJson(rank),
    "enabled" -> Json.toJson(rule.enabled), "properName" -> Json.toJson(rule.writesProperName)) ++
    rule.cinemaId.map(key => "cinema" -> JsString(key.value)) ++ rule.tag.map("tag" -> JsString(_)) ++
    rule.countries.map(countries => "countries" -> JsArray(countries.toSeq.map(_.code).sorted.map(JsString(_)))))

  /** A rule as [[encode]] wrote it; none for a field missing or of another type, a scope or a country this code does
   *  not know (a rule naming no countries holds in every country). */
  def decode(js: JsObject): Option[TitleRule] = {
    def text(field: String) = (js \ field).asOpt[String]
    val codes = (js \ "countries").asOpt[Seq[String]]
    val known = codes.map(_.flatMap(code => Country.all.find(_.code == code)))
    for {
      id          <- text("id")
      scope       <- text("scope").flatMap(RuleScope.byName)
      pattern     <- text("pattern")
      replacement <- text("replacement")
      reach       <- flagged(js, "all", MatchReach.EveryMatch, MatchReach.FirstMatch)
      order       <- (js \ "rank").asOpt[Int]
      state       <- flagged(js, "enabled", RuleState.Enabled, RuleState.Disabled)
      writes      <- flagged(js, "properName", ReplacementWords.ProperName, ReplacementWords.LanguageWords)
      if codes.map(_.size) == known.map(_.size)
    } yield TitleRule(id = id, scope = scope, cinemaId = (js \ "cinema").asOpt[String].map(TitleRuleKey(_)), pattern = pattern,
      replacement = replacement, reach = reach, order = order, state = state, tag = text("tag"), countries = known.map(_.toSet),
      writes = writes)
  }

  /** The `field` flag of `js` as the case it names: `set` when true, `unset` when false; none when missing. */
  private def flagged[A](js: JsObject, field: String, set: A, unset: A): Option[A] =
    (js \ field).asOpt[Boolean].map(flag => if (flag) set else unset)
}
