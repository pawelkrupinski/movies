package services.titles.rules

import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*

class TitleRuleWireSpec extends AnyFlatSpec with Matchers {

  // a real row: the first venue rule of the UK set, as a stored record of the rules writes it
  private val (rule, row) = {
    val rules = TitleRuleSet.forCountry(Country.UnitedKingdom).effectiveRules
    val venueRule = rules.find(_.cinemaId.isDefined).getOrElse(fail("the UK set holds no venue rule"))
    venueRule -> TitleRuleJson.encode(venueRule, rank = 7)
  }

  "A stored title rule" should "decode into its wire shape and back into the rule, at its rank" in {
    val wire = row.as[TitleRuleWire]
    wire.id shouldBe Some(rule.id)
    wire.cinema shouldBe rule.cinemaId.map(_.value)
    wire.rank shouldBe Some(7)
    TitleRuleJson.decode(wire) shouldBe Some(rule.copy(order = 7, note = None))   // a record keeps no note
  }

  it should "still decode with an optional field missing, and be no rule without a required one" in {
    (row - "tag" - "cinema" - "countries").as[TitleRuleWire].cinema shouldBe None
    TitleRuleJson.decode((row - "tag" - "cinema").as[TitleRuleWire]).map(_.cinemaId) shouldBe Some(None)
    TitleRuleJson.decode((row - "rank").as[TitleRuleWire]) shouldBe None
  }

  it should "read a mistyped field as none, and be no rule for it" in {
    val wire = (row ++ Json.obj("rank" -> "7", "countries" -> Json.arr("GB", 3))).as[TitleRuleWire]
    wire.rank shouldBe None
    wire.countries shouldBe None
    TitleRuleJson.decode(wire) shouldBe None
  }

  "A value that is no object" should "be no rule at all" in {
    JsString("x").validate[TitleRuleWire].isError shouldBe true
    Json.arr(row, 7).validate[Seq[TitleRuleWire]].isError shouldBe true
  }
}
