package tools

import models.{SlotFields, SourceData}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.{SeededProperties, SpacePaddingGens}
import services.evidence.FilmEvidence
import services.titles.{SamePerson, SearchTitles}

import java.util.Locale

/** A scraped field padded with no-break spaces (U+00A0, U+2007, U+202F) reads as the bare value, and one of only padding as absent:
 *  Java's `trim` keeps them, so each reader here trims with [[Spaces]]. */
class SpacePaddedFieldsSpec extends AnyFlatSpec with Matchers with SeededProperties {

  "SlotFields.countries and genres" should "drop a label of only no-break spaces and read a padded one as the bare one" in {
    forSeeded(SpacePaddingGens.padded) { case (before, name, after) =>
      SlotFields.countries(Seq(before + name + after, before + after), Locale.ENGLISH) shouldBe SlotFields.countries(Seq(name), Locale.ENGLISH)
      SlotFields.genres(Seq(before + name + after, before + after), Locale.ENGLISH) shouldBe SlotFields.genres(Seq(name), Locale.ENGLISH)
    }
  }

  "SamePerson" should "not call two credits of only no-break spaces the same person" in {
    SamePerson("\u00a0", "\u00a0") shouldBe false
    forSeeded(SpacePaddingGens.padded) { case (before, name, after) => SamePerson(before + name + after, name) shouldBe true }
  }

  "SearchTitles" should "drop a candidate title of only no-break spaces and read a padded one as the bare one" in {
    forSeeded(SpacePaddingGens.padded) { case (before, name, after) =>
      SearchTitles.wholeCandidates(before + name + after, Some(before + after), Seq("\u00a0")) shouldBe Seq(name)
      SearchTitles.candidates(before + name + after, Some(before + after)) shouldBe SearchTitles.candidates(name, None)
    }
  }

  "SourceData.castSet" should "hold a padded name as the bare one and no name of only padding" in {
    forSeeded(SpacePaddingGens.padded) { case (before, name, after) => SourceData.castSet(Seq(before + name + after, before + after)) shouldBe Set(name) }
  }

  "FilmEvidence.withDirectors" should "add a padded director as the bare name and none of only padding" in {
    forSeeded(SpacePaddingGens.padded) { case (before, name, after) =>
      FilmEvidence.empty.withDirectors(Seq(before + name + after, before + after)).directors shouldBe Seq(name)
    }
  }
}
