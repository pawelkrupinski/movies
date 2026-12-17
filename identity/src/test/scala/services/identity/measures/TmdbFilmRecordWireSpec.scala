package services.identity.measures

import java.nio.file.{Files, Paths}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.identity.measures.TmdbFilmRecordWire.*
import tools.ThePoint.thePoint

class TmdbFilmRecordWireSpec extends AnyFlatSpec with Matchers {

  private def recorded(name: String): JsObject = Json.parse(Files.readString(Paths.get(s"test/resources/fixtures/tmdb/$name"))).as[JsObject]

  "A recorded TMDB answer" should "decode into its wire shape: titles, credits and the release_dates block" in {
    val answer = recorded("movie_28_gb.json").as[Answer]
    answer.holdsTitle shouldBe true
    answer.title shouldBe Some("Apocalypse Now")
    answer.holdsCredits shouldBe true
    answer.credits.flatMap(_.crew).getOrElse(Nil).filter(_.job.contains("Director")).flatMap(_.name) shouldBe Seq("Francis Ford Coppola")
    answer.credits.flatMap(_.cast).map(_.nonEmpty) shouldBe Some(true)
    answer.runtime shouldBe Some(147)
    val dates = answer.releases.dates.getOrElse(fail("no release_dates block"))
    thePoint {
      dates.results.flatMap(_.country) should contain("GB")
      dates.results.find(_.country.contains("GB")).toSeq.flatMap(_.releases).flatMap(_.releaseDate).exists(_.startsWith("2019")) shouldBe true
    }
  }

  it should "still decode with an optional field missing, holding none of it" in {
    val answer = (recorded("movie_28_gb.json") - "credits" - "release_dates" - "runtime").as[Answer]
    thePoint {
      answer.holdsCredits shouldBe false
      answer.credits shouldBe None
      answer.releases.dates shouldBe None
      answer.runtime shouldBe None
      answer.title shouldBe Some("Apocalypse Now")
    }
  }

  it should "read a mistyped field as unknown, while still knowing the key was there" in {
    val answer = (recorded("movie_28_gb.json") ++ Json.obj("runtime" -> "147", "credits" -> "none", "title" -> 28,
      "release_dates" -> JsNull, "genres" -> Json.arr("Drama", Json.obj("id" -> 18)))).as[Answer]
    thePoint {
      answer.runtime shouldBe None
      answer.holdsCredits shouldBe true
      answer.credits shouldBe None
      answer.holdsTitle shouldBe true
      answer.title shouldBe None
      answer.releases.dates shouldBe Some(ReleaseDates(Nil))
      answer.genres shouldBe Some(Seq(None, Some(TmdbGenreId(18))))
    }
  }

  it should "be read from the text a recorder wrapped it in, unless that text is no JSON" in {
    val inner = recorded("movie_311_en.json")
    thePoint {
      Json.obj("text" -> Json.stringify(inner)).as[Answer] shouldBe inner.as[Answer]
      Json.obj("text" -> "<html>", "title" -> "Kept").as[Answer].title shouldBe Some("Kept")
    }
  }

  "A body that is no object" should "decode as an answer holding nothing" in {
    val empty = JsArray(Seq(JsNumber(1))).as[Answer]
    thePoint {
      empty.holdsTitle shouldBe false
      empty.releases shouldBe Releases(None, None, None, None)
      JsString("x").as[ReleaseDates] shouldBe ReleaseDates(Nil)
    }
  }
}
