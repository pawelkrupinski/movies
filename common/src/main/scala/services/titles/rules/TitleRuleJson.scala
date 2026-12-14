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

  /** A rule as [[encode]] wrote it, decoded ([[TitleRuleWire]]); none for a field missing or of another type, a scope or a
   *  country this code does not know (a rule naming no countries holds in every country). */
  def decode(wire: TitleRuleWire): Option[TitleRule] = {
    val known = wire.countries.map(_.flatMap(code => Country.all.find(_.code == code)))
    for {
      id          <- wire.id
      scope       <- wire.scope.flatMap(RuleScope.byName)
      pattern     <- wire.pattern
      replacement <- wire.replacement
      reach       <- wire.reach
      order       <- wire.rank
      state       <- wire.state
      writes      <- wire.writes
      if wire.countries.map(_.size) == known.map(_.size)
    } yield TitleRule(id = id, scope = scope, cinemaId = wire.cinema.map(TitleRuleKey(_)), pattern = pattern,
      replacement = replacement, reach = reach, order = order, state = state, tag = wire.tag, countries = known.map(_.toSet),
      writes = writes)
  }
}
