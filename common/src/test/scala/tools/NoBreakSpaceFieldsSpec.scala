package tools

import models.{SlotFields, SourceData}
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.SeededProperties
import services.evidence.FilmEvidence
import services.titles.{SamePerson, SearchTitles}

import java.util.Locale

/** A scraped field padded with no-break spaces (U+00A0, U+2007, U+202F) reads as the bare value, and one of only padding as absent:
 *  Java's `trim` keeps them, so each reader here trims with [[Spaces]]. */
class NoBreakSpaceFieldsSpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val genPadding: Gen[String] =
    Gen.choose(0, 5).flatMap(Gen.listOfN(_, Gen.oneOf(" ", "\t", "\u00a0", "\u2007", "\u202f"))).map(_.mkString)

  private val genName: Gen[String] = Gen.choose(3, 8).flatMap(Gen.listOfN(_, Gen.oneOf("a", "k", "Z", "é", "7"))).map(_.mkString)

  private val genPadded: Gen[(String, String, String)] = Gen.zip(genPadding, genName, genPadding)

  "SlotFields.countries and genres" should "drop a label of only no-break spaces and read a padded one as the bare one" in {
    forSeeded(genPadded) { case (before, name, after) =>
      SlotFields.countries(Seq(before + name + after, before + after), Locale.ENGLISH) shouldBe SlotFields.countries(Seq(name), Locale.ENGLISH)
      SlotFields.genres(Seq(before + name + after, before + after), Locale.ENGLISH) shouldBe SlotFields.genres(Seq(name), Locale.ENGLISH)
    }
  }

  "SamePerson" should "not call two credits of only no-break spaces the same person" in {
    SamePerson("\u00a0", "\u00a0") shouldBe false
    forSeeded(genPadded) { case (before, name, after) => SamePerson(before + name + after, name) shouldBe true }
  }

  "SearchTitles" should "drop a candidate title of only no-break spaces and read a padded one as the bare one" in {
    forSeeded(genPadded) { case (before, name, after) =>
      SearchTitles.wholeCandidates(before + name + after, Some(before + after), Seq("\u00a0")) shouldBe Seq(name)
      SearchTitles.candidates(before + name + after, Some(before + after)) shouldBe SearchTitles.candidates(name, None)
    }
  }

  "SourceData.castSet" should "hold a padded name as the bare one and no name of only padding" in {
    forSeeded(genPadded) { case (before, name, after) => SourceData.castSet(Seq(before + name + after, before + after)) shouldBe Set(name) }
  }

  "FilmEvidence.withDirectors" should "add a padded director as the bare name and none of only padding" in {
    forSeeded(genPadded) { case (before, name, after) =>
      FilmEvidence.empty.withDirectors(Seq(before + name + after, before + after)).directors shouldBe Seq(name)
    }
  }
}
