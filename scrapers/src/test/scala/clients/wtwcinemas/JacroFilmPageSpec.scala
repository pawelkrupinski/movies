package clients.wtwcinemas

import java.time.Instant

import clients.tools.{FakeHttpFetch, FixtureFile}
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.{DetailFetchOutcome, FilmDetail}
import services.cinemas.uk.{JacroFilmPage, WtwCinemasClient}

/**
 * Replays REAL film pages of the two Jacro sites through their ONE reader: Reel Burnley's (`reelcinemas.co.uk/burnley/film/<id>/…`,
 * 2026-12-03/04, trimmed to the film's block) and WTW Wadebridge's (`wtwcinemas.co.uk/wadebridge/film/5586/…`, 2026-12-04,
 * its film block and trailer). NEVER hits the network.
 */
class JacroFilmPageSpec extends AnyFlatSpec with Matchers with OptionValues {

  private def reel(path: String): FilmDetail = JacroFilmPage.parse(FixtureFile.read(s"test/resources/fixtures/reel/reelcinemas.co.uk/burnley/film/$path.html"))
  private val wtwPath = "wadebridge/film/5586/the-hunger-games-sunrise-on-the-reaping"
  private val wtw = JacroFilmPage.parse(FixtureFile.read(s"test/resources/fixtures/wtw-cinemas/wtwcinemas.co.uk/$wtwPath.html"))

  "A Reel film page" should "state the director, cast, rating, runtime, genre, synopsis and trailer" in {
    val buddy = reel("5153/buddy")
    buddy.director shouldBe Seq("Casper Kelly")
    buddy.cast shouldBe Seq("Keegan-Michael Key", "Delaney Quinn", "Tristan Borders")
    buddy.ageRating.value shouldBe "15"
    buddy.runtimeMinutes.value shouldBe 96
    buddy.genres shouldBe Seq("Horror")
    buddy.synopsis.value should startWith("Set inside a children’s television show gone horribly wrong")
    buddy.synopsis.value should not include "Directed by"
    buddy.trailerUrl.value should include("youtube.com/embed/JRD306GgmG4")
  }

  it should "state a live event's facts and no director where the venue gives none (RBO Götterdämmerung)" in {
    val opera = reel("3917/rbo-20262027-gtterdmmerung")
    opera.genres shouldBe Seq("Opera")
    opera.runtimeMinutes.value shouldBe 350
    opera.director shouldBe empty
  }

  "A WTW film page" should "state the director, cast, runtime, synopsis and trailer its schedule card lacks" in {
    wtw.director shouldBe Seq("Francis Lawrence")
    wtw.cast shouldBe Seq("Jesse Plemons", "Joseph Zada", "Mckenna Grace")
    wtw.runtimeMinutes.value shouldBe 158
    wtw.synopsis.value should startWith("Return to the world of Panem 24 years before")
    wtw.trailerUrl.value shouldBe "https://www.youtube.com/embed/fS35YSjopjE"
  }

  "Either" should "state no year, and read a page with nothing on it as an empty detail" in {
    wtw.releaseYear shouldBe None
    reel("5153/buddy").releaseYear shouldBe None
    JacroFilmPage.parse("<html><body></body></html>") shouldBe FilmDetail()
  }

  private val site = "https://wtwcinemas.co.uk/wadebridge"
  private def client(http: FakeHttpFetch) = new WtwCinemasClient(http, site, UkRoster("WTWRegalWadebridge"), () => Instant.EPOCH)

  "A WTW venue" should "read a film's page through the detail fetch, one request" in {
    val asked = new java.util.concurrent.ConcurrentLinkedQueue[String]
    val http  = new FakeHttpFetch("wtw-cinemas") { override def get(url: String): String = { asked.add(url); super.get(url) } }
    client(http).fetchDetail(s"$site/film/5586/the-hunger-games-sunrise-on-the-reaping") match {
      case DetailFetchOutcome.Fetched(detail) => detail.director shouldBe Seq("Francis Lawrence")
      case other                              => fail(s"expected the page, got $other")
    }
    asked.size shouldBe 1
  }

  it should "ask for no page off its own site: the flicks.co.uk link a listing kept from the retired source" in {
    val http = new FakeHttpFetch("wtw-cinemas") { override def get(url: String): String = throw new java.io.IOException(s"asked for $url") }
    client(http).fetchDetail("https://www.flicks.co.uk/movie/verity/") shouldBe DetailFetchOutcome.Fetched(FilmDetail())
  }
}
