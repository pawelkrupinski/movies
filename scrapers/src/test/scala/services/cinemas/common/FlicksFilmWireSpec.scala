package services.cinemas.common

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.cinemas.common.FlicksFilmWire.{FlicksMovie, given}
import tools.JsonLdBlocks

/** The Flicks film page's `Movie` wire DTO: a recorded block decodes, an absent or oddly typed field still decodes. */
class FlicksFilmWireSpec extends AnyFlatSpec with Matchers {

  private val Pages = Seq("www.flicks.us/movie/shiva-re-release", "www.flicks.us/movie/crocodile-dundee-the-encore-cut",
    "www.flicks.us/movie/pans-labyrinth", "www.flicks.us/movie/a-night-at-the-opera",
    "www.flicks.us/movie/lawrence-of-arabia-50th-anniversary-restoration", "www.flicks.co.uk/movie/empire-of-the-sun",
    "www.flicks.co.uk/movie/nt-live-golden-boy").map(name => name -> FixtureFile.read(s"test/resources/fixtures/flicks/$name.html"))

  "the DTO" should "decode the recorded Movie block" in {
    val block = JsonLdBlocks.parsed(Pages.head._2).collectFirst { case o: JsObject if (o \ "@type").asOpt[String].contains("Movie") => o }.get
    val movie = block.as[FlicksMovie]
    movie.name should not be empty
    movie.director should not be empty
  }

  it should "decode a block with every field absent" in {
    Json.obj().as[FlicksMovie] shouldBe FlicksMovie(None, None, None, Nil, Nil, None, None, Nil, None)
  }

  it should "read a field of another type as absent, a lone string as a one-item list" in {
    val movie = Json.obj("name" -> 3, "actor" -> "Cary Grant ", "director" -> Json.arr(" A ", 1, "", "B"), "genre" -> Json.obj(),
      "trailer" -> "x", "duration" -> Json.arr()).as[FlicksMovie]
    (movie.name, movie.actor, movie.director, movie.genre, movie.trailerUrl, movie.duration) shouldBe
      ((None, Seq("Cary Grant"), Seq("A", "B"), Nil, None, None))
  }
}
