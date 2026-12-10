package services.titles.rules

import models.{CinemaCityKinepolis, Helios, HeliosMagnolia, KinoApollo, Multikino, MultikinoMlociny}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TitleRuleKeySpec extends AnyFlatSpec with Matchers {

  "TitleRuleKey" should "collapse all venues of a chain onto one key" in {
    TitleRuleKey.of(CinemaCityKinepolis) shouldBe TitleRuleKey("cinema-city")
    TitleRuleKey.of(Helios)              shouldBe TitleRuleKey("helios")
    TitleRuleKey.of(HeliosMagnolia)      shouldBe TitleRuleKey("helios")
    TitleRuleKey.of(Multikino)           shouldBe TitleRuleKey("multikino")
    TitleRuleKey.of(MultikinoMlociny)    shouldBe TitleRuleKey("multikino")
  }

  it should "slug a standalone cinema's display name, deburring Polish letters" in {
    TitleRuleKey.of(KinoApollo)               shouldBe TitleRuleKey("kino-apollo")
    TitleRuleKey.of("Kino Pałacowe")          shouldBe TitleRuleKey("kino-palacowe")
  }

  it should "collapse both BoK venues onto one shared key" in {
    TitleRuleKey.of("Kino na Boku")     shouldBe TitleRuleKey("bok")
    TitleRuleKey.of("Kino Głębocka 66") shouldBe TitleRuleKey("bok")
  }

  it should "key ß-carrying German venues on the frozen fold, not the URL one" in {
    // Rule keys are a FROZEN key space — rules are persisted against them. The
    // shared slugger's URL policy maps ß→ss (so film permalinks read
    // "grosse-freiheit" not "groe-freiheit"), which would silently re-key the
    // 15 German venues whose display name carries one and orphan their rules.
    // These assertions pin the pre-extraction bytes.
    TitleRuleKey.of("Kino Weißhaus")     shouldBe TitleRuleKey("kino-wei-haus")
    TitleRuleKey.of("Filmpalast Meißen") shouldBe TitleRuleKey("filmpalast-mei-en")
    tools.Slugify("Kino Weißhaus")       shouldBe "kino-weisshaus"   // the URL policy, for contrast
  }
}
