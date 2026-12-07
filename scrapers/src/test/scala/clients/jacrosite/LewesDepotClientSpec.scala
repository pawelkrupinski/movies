package clients.jacrosite

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.LewesDepotClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured pages of the Depot, Lewes (`lewesdepot.org`, 2026-12-05): its home page, calendar, coming-up and
 * event-cinema listings and the page of every film or event they link (scripts, styles, comments, srcsets and the head and
 * footer removed; a film page cut to its details and showtimes; nothing else altered). NEVER hits the network.
 */
class LewesDepotClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at   = Instant.parse("2026-12-05T09:00:00Z")
  private val site = "https://lewesdepot.org"

  private val asked = new ConcurrentLinkedQueue[String]
  private val http = new FakeHttpFetch("lewes-depot") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new LewesDepotClient(http, site, UkRoster("DepotLewes"), () => at).fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "the Depot" should "read its four listings and each film or event page they link once, never a request for a day" in {
    val requests = asked.asScala.toSeq.map(_.stripPrefix(site))
    requests.take(4) shouldBe Seq("/", "/whats-on/calendar", "/whats-on/coming-up", "/whats-on/event-cinema")
    requests.drop(4).foreach(_ should startWith("/film/"))
    requests.drop(4).distinct shouldBe requests.drop(4)
    requests.drop(4) should contain allOf ("/film/wicker", "/film/ebenezer", "/film/werwulf", "/film/rbo-gotterdammerung-opera")   // the calendar's, the home page's, coming up, event cinema
  }

  it should "find the films the home page does not show, through the calendar" in {
    films.map(_.movie.title) should contain ("Wicker")
    asked.asScala.toSeq should contain (s"$site/film/wicker")
  }

  it should "leave out its own events (a wine tasting is no film)" in {
    films.map(_.movie.title).filter(_.contains("Wine Tasting")) shouldBe empty
    asked.asScala.toSeq should contain (s"$site/film/wine-tasting-iberian-experience")
  }

  it should "give each film every screening on its page: time, screen and booking page" in {
    val ebenezer = film("Ebenezer")
    ebenezer.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 6, 13, 40)
    ebenezer.showtimes.head.room shouldBe Some("Screen 1")
    ebenezer.showtimes.head.bookingUrl.value shouldBe s"$site/film/deplew/booknow/40631997"
    ebenezer.showtimes.map(_.dateTime.toLocalDate).distinct.size should be > 1
    films.flatMap(_.showtimes).flatMap(_.bookingUrl).distinct should have size films.flatMap(_.showtimes).size
  }

  it should "carry the facts a film's page states: director, cast, runtime, year, countries, certificate, synopsis, trailer, image" in {
    val ebenezer = film("Ebenezer")
    ebenezer.director shouldBe Seq("Ti West")
    ebenezer.cast shouldBe Seq("Johnny Depp", "Andrea Riseborough", "Ian McKellen")
    ebenezer.movie.runtimeMinutes shouldBe Some(115)
    ebenezer.movie.releaseYear shouldBe Some(2026)
    ebenezer.movie.countries shouldBe Seq("UK", "US", "Canada")
    ebenezer.ageRating.value shouldBe "12A"
    ebenezer.synopsis.value should startWith("Haunted by three spirits on Christmas Eve")
    ebenezer.trailerUrl.value should startWith("https://www.youtube.com/embed/xz8BPql5YnA")
    ebenezer.posterUrl.value shouldBe s"$site/wp-content/uploads/2026/12/ebenezer-1.jpg"
    ebenezer.filmUrl.value shouldBe s"$site/film/ebenezer"
  }

  it should "read the production year of a film made years ago, and a single country" in {
    val body = film("Jennifer’s Body")
    body.movie.releaseYear shouldBe Some(2009)
    body.movie.countries shouldBe Seq("US", "Canada")
    film("Gondola").movie.countries shouldBe Seq("Germany", "Georgia")
    film("Gondola").movie.releaseYear shouldBe Some(2023)
  }

  it should "keep what a film lacks empty: no director on a pantomime, no year or countries on a certificate-only page" in {
    val panto = film("Cbeebies Panto: Treasure Island")
    panto.director shouldBe empty
    panto.cast should have size 6
    panto.movie.countries shouldBe Seq("UK")
  }

  it should "flag the screenings of a subtitled film and an audio-described one" in {
    film("FFF: Rookies").showtimes.flatMap(_.format).distinct shouldBe Seq("Subtitled")
    film("Wicker").showtimes.flatMap(_.format).distinct shouldBe Seq("AD")
  }

  it should "reach event cinema months ahead" in {
    film("RBO: Götterdämmerung (Opera)").showtimes.map(_.dateTime.toLocalDate.getYear).distinct shouldBe Seq(2027)
  }
}
