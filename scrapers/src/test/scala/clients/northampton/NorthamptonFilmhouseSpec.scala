package clients.northampton

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.NorthamptonFilmhouseClient

import scala.jdk.CollectionConverters.*

/**
 * The Northampton Filmhouse, moved off the retired flicks.co.uk onto its own site, replayed from REAL captures (2026-12-06): the
 * what's-on page (57 film cards; cut to five) and the film page of each of those, whose "Screening Dates" list every screening it
 * has on sale. NEVER hits the network.
 */
class NorthamptonFilmhouseSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at   = Instant.parse("2026-12-06T09:00:00Z")
  private val base = "https://northamptonfilmhouse.com"

  private val (films, asked) = {
    val log  = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("northampton-filmhouse") {
      override def get(url: String): String = { log.add(url); super.get(url) }
    }
    (new NorthamptonFilmhouseClient(http, base, UkRoster("NorthamptonFilmhouse"), () => at).fetch(), log.asScala.toSeq)
  }
  private val byTitle = films.map(f => f.movie.title -> f).toMap

  "the Filmhouse's what's-on page" should "be one request and one page for each film, never one for a day" in {
    asked shouldBe s"$base/whats-on/" +: Seq("everest-the-other-side", "ray-gunn", "ebenezer", "the-met-opera-samson-et-dalila", "wonderful-life").map(slug => s"$base/films/$slug/")
  }

  it should "give each film once, with every screening its page lists, to the last day it has on sale" in {
    byTitle.keySet shouldBe Set("Everest: The Other Side", "Ray Gunn", "The Met Opera: Samson et Dalila", "Ebenezer", "It’s A Wonderful Life (80th Anniversary)")
    byTitle("Everest: The Other Side").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 9, 20, 15))
    byTitle("Ray Gunn").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 6, 16, 20), LocalDateTime.of(2026, 12, 7, 18, 45), LocalDateTime.of(2026, 12, 8, 20, 15),
      LocalDateTime.of(2026, 12, 9, 17, 20), LocalDateTime.of(2026, 12, 10, 17, 20))
    byTitle("Ebenezer").showtimes should have size 11
    byTitle("Ebenezer").showtimes.last.dateTime shouldBe LocalDateTime.of(2026, 12, 26, 12, 15)
    byTitle("It’s A Wonderful Life (80th Anniversary)").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 18, 14, 45), LocalDateTime.of(2026, 12, 21, 18, 45), LocalDateTime.of(2026, 12, 24, 11, 50))
  }

  it should "book a screening on its own ticket link where the page gives one, else on the film's ticket page, and mark a captioned one" in {
    val gunn = byTitle("Ray Gunn")
    gunn.showtimes.map(_.bookingUrl.value).toSet shouldBe Set("https://tickets.northamptonfilmhouse.com/overview/106575", "https://tickets.northamptonfilmhouse.com/106575/106580")
    val captioned = gunn.showtimes.find(_.dateTime == LocalDateTime.of(2026, 12, 9, 17, 20)).value
    captioned.bookingUrl.value shouldBe "https://tickets.northamptonfilmhouse.com/106575/106580"
    captioned.format shouldBe List("Subtitled")
    gunn.showtimes.filterNot(_ eq captioned).flatMap(_.format) shouldBe empty
    byTitle("Ebenezer").showtimes.find(_.dateTime == LocalDateTime.of(2026, 12, 9, 14, 0)).value.bookingUrl.value shouldBe "https://tickets.northamptonfilmhouse.com/106114/106652"
  }

  it should "carry the year, certificate, running time and genres of the film's header" in {
    val gunn = byTitle("Ray Gunn")
    gunn.movie.releaseYear shouldBe Some(2026)
    gunn.ageRating.value shouldBe "PG"
    gunn.movie.runtimeMinutes shouldBe Some(119)
    gunn.movie.genres shouldBe Seq("Adventure", "Animation", "Family", "Mystery", "Sci-Fi")
    byTitle("It’s A Wonderful Life (80th Anniversary)").movie.releaseYear shouldBe Some(1946)
    byTitle("It’s A Wonderful Life (80th Anniversary)").ageRating.value shouldBe "U"
    byTitle("The Met Opera: Samson et Dalila").ageRating shouldBe None
    byTitle("The Met Opera: Samson et Dalila").movie.runtimeMinutes shouldBe Some(234)
  }

  it should "read the director, cast, whole synopsis, trailer, poster and page from the film's page" in {
    val gunn = byTitle("Ray Gunn")
    gunn.director shouldBe Seq("Brad Bird")
    gunn.cast shouldBe Seq("Sam Rockwell", "Scarlett Johansson", "Tom Waits", "Alan Tudyk", "Matt Berry")
    gunn.synopsis.value should startWith("From the director of The Incredibles")
    gunn.synopsis.value should include("In Metropia, a gigantic city in an alternate future")
    gunn.synopsis.value should not include "Guardian"
    gunn.synopsis.value should not include "Captioned"
    gunn.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=oAmCTknTA6I"
    gunn.posterUrl.value should startWith("https://northamptonfilmhouse.com/wp-content/uploads/2026/11/Ray_Gunn")
    gunn.filmUrl.value shouldBe s"$base/films/ray-gunn/"
    byTitle("Everest: The Other Side").director shouldBe Seq("Jimmy Chin", "Elizabeth Chai Vasarhelyi")
    byTitle("Everest: The Other Side").synopsis.value should startWith("From the BAFTA and Academy Award-winning directors")
  }

  it should "offer no director, cast or trailer for an opera relay whose page states none" in {
    val opera = byTitle("The Met Opera: Samson et Dalila")
    opera.director shouldBe empty
    opera.cast shouldBe empty
    opera.trailerUrl shouldBe None
    opera.movie.genres shouldBe empty
    opera.synopsis.value should startWith("Music by Camille Saint-Saëns")
  }
}
