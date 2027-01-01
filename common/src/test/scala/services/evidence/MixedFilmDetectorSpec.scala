package services.evidence

import tools.SpecClock.given

import models.SourceData
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer

/** Director credits compared across spellings, and the venue's denial they veto; production rows, with the
 *  cinemas' own published fields. */
class MixedFilmDetectorSpec extends AnyFlatSpec with Matchers {

  "a director credit" should "be read the same however the name is ordered" in {
    MixedFilmDetector.creditSamePerson(Seq("Makoto Shinkai"), Seq("Shinkai Makoto"), titleNormalizer) shouldBe true
  }

  /** Whole-name, not per-word: two directors sharing a given name are still two directors. */
  it should "not be one person for sharing a given name" in {
    MixedFilmDetector.creditSamePerson(Seq("Michael Bay"), Seq("Michael Mann"), titleNormalizer) shouldBe false
  }

  it should "be found inside a crew packed into one comma-separated string" in {
    MixedFilmDetector.creditSamePerson(Seq("Simon Farnaby, Ben Gregor"), Seq("Ben Gregor"), titleNormalizer) shouldBe true
  }

  /** Verify scrape recording #31, kinowo_de: Capitol Lichtspiele Kornwestheim lists "2 Aile
   *  Arasinda" as 2017 by "Ozan Aciktan"; TMDB 1301248 is the 2026 sequel by "Ozan Açıktan".
   *  The year alone is a venue's slip — the director is one man, so the venue does NOT deny the
   *  film. The dotless "ı" is its own letter, not an accented "i": NFD leaves it alone, and a key
   *  that folds by decomposition deleted it ("acktan"), reading one director as two. */
  it should "read a director spelt with a dotless i as the one spelt without it" in {
    val venue = SourceData(title = Some("2 Aile Arasinda"), releaseYear = Some(2017), director = Seq("Ozan Aciktan"))
    val tmdb  = SourceData(title = Some("2 Aile Arasında"), releaseYear = Some(2026), director = Seq("Ozan Açıktan"))

    MixedFilmDetector.creditSamePerson(Seq("Ozan Aciktan"), Seq("Ozan Açıktan"), titleNormalizer) shouldBe true
    MixedFilmDetector.deniesFilm(venue, tmdb, titleNormalizer) shouldBe false
  }

  /** Verify scrape recording #100, kinowo_uk: Tyneside Newcastle lists "Akira [2026]" (its
   *  re-release) by "Katsuhiro Ohtomo"; TMDB 149 is the 1988 film by "Katsuhiro Otomo". One man,
   *  Ōtomo, in two romanisations: passport Hepburn writes the long ō as "oh", plain Hepburn drops the
   *  macron. Read as two people, the re-release year made the venue deny its own film. */
  it should "read a long vowel romanised as oh the same as a plain o" in {
    val venue = SourceData(title = Some("Akira [2026]"), releaseYear = Some(2026), director = Seq("Katsuhiro Ohtomo"))
    val tmdb  = SourceData(title = Some("Akira"), releaseYear = Some(1988), director = Seq("Katsuhiro Otomo"))

    MixedFilmDetector.creditSamePerson(Seq("Katsuhiro Ohtomo"), Seq("Katsuhiro Otomo"), titleNormalizer) shouldBe true
    MixedFilmDetector.deniesFilm(venue, tmdb, titleNormalizer) shouldBe false
  }
}
