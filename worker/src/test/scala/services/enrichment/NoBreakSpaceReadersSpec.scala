package services.enrichment

import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.SeededProperties
import services.enrichment.scraping.JsonLdMovieWire

/** A name or title a feed pads with no-break spaces (Java's `trim` keeps U+00A0, U+2007, U+202F) reads as the bare one, and a blank one as absent. */
class NoBreakSpaceReadersSpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val genPadding: Gen[String] =
    Gen.choose(0, 5).flatMap(Gen.listOfN(_, Gen.oneOf(" ", "\t", "\u00a0", "\u2007", "\u202f"))).map(_.mkString)
  private val genName: Gen[String] = Gen.choose(3, 8).flatMap(Gen.listOfN(_, Gen.oneOf("a", "k", "Z", "é", "7"))).map(_.mkString)
  private val genPadded: Gen[(String, String, String)] = Gen.zip(genPadding, genName, genPadding)

  "JsonLdMovieWire.Movie credits" should "read a padded name as the bare one and drop a blank one" in {
    forSeeded(genPadded) { case (before, name, after) =>
      val people = Seq(JsonLdMovieWire.Person(Some(before + name + after)), JsonLdMovieWire.Person(Some(before + after)))
      val movie  = JsonLdMovieWire.Movie(None, None, None, people, people)
      movie.directors shouldBe Seq(name)
      movie.actors shouldBe Seq(name)
    }
  }

  "CinemetaClient.candidate" should "read a padded name as the bare one and none for a blank name" in {
    forSeeded(genPadded) { case (before, name, after) =>
      CinemetaClient.candidate(CinemetaWire.Meta(Some("tt1"), Some(before + name + after), None)).map(_.name) shouldBe Some(name)
      CinemetaClient.candidate(CinemetaWire.Meta(Some("tt1"), Some(before + after), None)) shouldBe None
    }
  }
}
