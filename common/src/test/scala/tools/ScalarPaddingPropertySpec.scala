package tools

import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.SeededProperties

/** The padding a scraped site puts round a value is any space, no-break ones included: a padded value reads as the bare one, a value of only padding as absent. */
class ScalarPaddingPropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val genPadding: Gen[String] =
    Gen.choose(0, 6).flatMap(Gen.listOfN(_, Gen.oneOf(" ", "\t", "\n", "\u00a0", "\u2007", "\u202f", "\u2003"))).map(_.mkString)

  private val genCore: Gen[String] = Gen.choose(1, 8).flatMap(Gen.listOfN(_, Gen.oneOf("a", "Z", "7", "é", "日", "-"))).map(_.mkString)

  "JsonScalars.text" should "read a padded value as the bare one and a value of only padding as absent" in {
    forSeeded(Gen.zip(genPadding, genCore, genPadding)) { case (before, core, after) =>
      JsonScalars.text(Json.toJson(before + core + after)) shouldBe Some(core)
      JsonScalars.text(Json.toJson(before + after)) shouldBe None
    }
  }

  "WireReads.numberOrText" should "read a padded number's digits" in {
    forSeeded(Gen.zip(genPadding, Gen.choose(0, 100), genPadding)) { case (before, n, after) =>
      Json.toJson(s"$before$n$after").validate(using WireReads.numberOrText).asOpt shouldBe Some(n)
    }
  }

  "Whitespace.collapsedSpaces" should "fold a run of any spaces, no-break ones included, to one space" in {
    import Whitespace.collapsedSpaces
    forSeeded(Gen.zip(genPadding, genCore, genPadding, genCore, genPadding)) { case (before, left, between, right, after) =>
      val gap = if between.isEmpty then " " else between
      (before + left + gap + right + after).collapsedSpaces shouldBe s"$left $right"
    }
  }

  "Spaces.withPlainSpaces" should "make each space separator a plain space and keep every other character" in {
    import Spaces.withPlainSpaces
    "a\u00a0b\u2007c\u202fd e".withPlainSpaces shouldBe "a b c d e"
  }
}
