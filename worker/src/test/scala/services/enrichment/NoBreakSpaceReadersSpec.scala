package services.enrichment

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.{SeededProperties, SpacePaddingGens}
import services.enrichment.scraping.JsonLdMovieWire

/** A name or title a feed pads with no-break spaces (Java's `trim` keeps U+00A0, U+2007, U+202F) reads as the bare one, and a blank one as absent. */
class NoBreakSpaceReadersSpec extends AnyFlatSpec with Matchers with SeededProperties {

  "JsonLdMovieWire.Movie credits" should "read a padded name as the bare one and drop a blank one" in {
    forSeeded(SpacePaddingGens.padded) { case (before, name, after) =>
      val people = Seq(JsonLdMovieWire.Person(Some(before + name + after)), JsonLdMovieWire.Person(Some(before + after)))
      val movie  = JsonLdMovieWire.Movie(None, None, None, people, people)
      movie.directors shouldBe Seq(name)
      movie.actors shouldBe Seq(name)
    }
  }

  "CinemetaClient.candidate" should "read a padded name as the bare one and none for a blank name" in {
    forSeeded(SpacePaddingGens.padded) { case (before, name, after) =>
      CinemetaClient.candidate(CinemetaWire.Meta(Some("tt1"), Some(before + name + after), None)).map(_.name) shouldBe Some(name)
      CinemetaClient.candidate(CinemetaWire.Meta(Some("tt1"), Some(before + after), None)) shouldBe None
    }
  }
}
