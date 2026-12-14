package services.cinemas.common

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.cinemas.common.FlicksFilmWire.{FlicksMovie, given}
import tools.{Equivalence, JsonLdBlocks}

import java.time.LocalDate

/** The Flicks film page's `Movie` wire DTO: a recorded block decodes, an absent or oddly typed field still decodes, and the
 *  DTO reader gives what the hand-lookup reader it replaced gave on every recorded page and one-value variant. */
class FlicksFilmWireSpec extends AnyFlatSpec with Matchers {

  private val Today = LocalDate.of(2026, 10, 6)
  private val Pages = Seq("www.flicks.us/movie/shiva-re-release", "www.flicks.us/movie/crocodile-dundee-the-encore-cut",
    "www.flicks.us/movie/pans-labyrinth", "www.flicks.us/movie/a-night-at-the-opera",
    "www.flicks.us/movie/lawrence-of-arabia-50th-anniversary-restoration", "www.flicks.co.uk/movie/empire-of-the-sun",
    "www.flicks.co.uk/movie/nt-live-golden-boy").map(name => name -> FixtureFile.read(s"test/resources/fixtures/flicks/$name.html"))
  private val Keys = Seq("name", "dateCreated", "description", "actor", "director", "duration", "countryOfOrigin", "genre", "trailer")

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

  "the DTO reader" should "read every variant of the recorded pages as the hand-lookup reader did" in {
    val oddities = WireVariants.Oddities :+ Json.obj("url" -> " u ")
    val variants = Pages.flatMap { case (name, html) =>
      val block = JsonLdBlocks.scripts(html).find(text => scala.util.Try(Json.parse(text)).toOption.exists(_.toString.contains("\"Movie\""))).get
      val movie = Json.parse(block).as[JsObject]
      val altered = Keys.flatMap(key => (None +: oddities.map(Some(_))).map(odd => odd.fold(movie - key)(v => movie + (key -> v))))
      (movie +: altered).map(m => (name, html.replace(block, m.toString)))
    }
    val render = (parse: (String, String, LocalDate) => FilmDetail) => (variant: (String, String)) =>
      Seq(scala.util.Try(parse(variant._2, variant._1, Today)).fold(e => s"threw ${e.getClass.getSimpleName}", _.toString))
    val verdict = Equivalence.assertEquivalent(variants, render(FrozenFlicksFilmPage.parse), render(FlicksFilmPage.parse),
      minimum = 50, show = _.toString.take(80))
    verdict.mismatched shouldBe 0
  }
}
