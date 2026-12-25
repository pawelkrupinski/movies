package clients.glitterfish

import java.time.Instant

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import clients.tools.{FakeHttpFetch, FixtureFile}
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.uk.{GlitterfishFilmPage, GlitterfishGuideClient}

/**
 * Replays REAL film pages of the Glitterfish platform (2026-12-04): The Light Walsall's The Nightmare Before Christmas (the
 * facts in `div.tags`) and Parkway Louth's The Hunger Games (the facts in `article.details`, trimmed to the film's block and
 * trailer script). NEVER hits the network.
 */
class GlitterfishFilmPageSpec extends AnyFlatSpec with Matchers with OptionValues {

  private def read(path: String) = GlitterfishFilmPage.parse(FixtureFile.read(s"test/resources/fixtures/glitterfish/$path"))

  "The Light's film page" should "state the director, cast, genres, runtime, synopsis and trailer" in {
    val film = read("walsall.thelight.co.uk/the-nightmare-before-christmas.html")
    film.director shouldBe Seq("Henry Selick")
    film.cast should contain allOf ("Paul Reubens", "Danny Elfman")
    film.genres shouldBe Seq("Animation", "Family", "Fantasy")
    film.runtimeMinutes shouldBe Some(73)
    film.synopsis.value should include ("Jack's journey of self-discovery")
    film.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=wr6N_hZyBCk")
  }

  "Parkway's film page" should "state the same facts from its own markup" in {
    val film = read("louth.parkwaycinemas.co.uk/hunger-games-sunrise-on-the-reaping.html")
    film.director shouldBe Seq("Francis Lawrence")
    film.cast shouldBe Seq("Jason Zada", "Jesse Plemons")
    film.genres shouldBe Seq("Action / Adventure", "Family")
    film.runtimeMinutes shouldBe Some(158)
    film.synopsis.value should startWith ("The Hunger Games: Sunrise on the Reaping will revisit")
    film.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=fS35YSjopjE")
  }

  "The client's deferred detail" should "read the venue's own film page and leave a foreign link alone" in {
    val client = new GlitterfishGuideClient(new FakeHttpFetch("glitterfish"), "https://walsall.thelight.co.uk", UkRoster("TheLightWalsall"), () => Instant.parse("2026-12-04T10:00:00Z"), new FakeHttpFetch("glitterfish"))
    client.fetchFilmDetail("https://walsall.thelight.co.uk/the-nightmare-before-christmas.html").value.director shouldBe Seq("Henry Selick")
    client.fetchFilmDetail("https://www.flicks.co.uk/movie/x/").value.director shouldBe empty
  }

  it should "read a platform's film page once for every venue, at the one host, through the shared cache" in {
    val asked  = new java.util.concurrent.ConcurrentLinkedQueue[String]
    val shared = new _root_.tools.CachingDetailFetch(new FakeHttpFetch("glitterfish") { override def get(url: String): String = { asked.add(url); super.get(url) } }, 2.hours, maintenance = java.util.concurrent.ForkJoinPool.commonPool())
    def venue(origin: String, name: String) = new GlitterfishGuideClient(new FakeHttpFetch("glitterfish"), origin, UkRoster(name), () => Instant.EPOCH, shared)
    val light   = Seq("walsall" -> "TheLightWalsall", "sheffield" -> "TheLightSheffield", "bolton" -> "TheLightBolton")
    val details = light.map { case (town, name) => venue(s"https://$town.thelight.co.uk", name).fetchFilmDetail(s"https://$town.thelight.co.uk/the-nightmare-before-christmas.html").value }
    details.map(_.director).distinct shouldBe Seq(Seq("Henry Selick"))
    val parkway = Seq("louth" -> "ParkwayCinemaLouth", "cleethorpes" -> "ParkwayCleethorpes").map { case (town, name) =>
      venue(s"https://$town.parkwaycinemas.co.uk", name).fetchFilmDetail(s"https://$town.parkwaycinemas.co.uk/hunger-games-sunrise-on-the-reaping").value }
    parkway.map(_.director).distinct shouldBe Seq(Seq("Francis Lawrence"))
    asked.asScala.toSeq shouldBe Seq("https://walsall.thelight.co.uk/the-nightmare-before-christmas.html", "https://louth.parkwaycinemas.co.uk/hunger-games-sunrise-on-the-reaping")
  }
}
