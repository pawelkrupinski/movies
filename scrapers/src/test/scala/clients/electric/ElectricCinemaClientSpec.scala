package clients.electric

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{ElectricCinemaClient, ElectricCinemaId}

import scala.jdk.CollectionConverters.*

/**
 * Replays the REAL data file behind Electric Cinema's programme pages (captured 2026-12-04, trimmed to five of its films and
 * their screenings in both venues). NEVER hits the network.
 */
class ElectricCinemaClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://www.electriccinema.co.uk"
  private val now    = () => Instant.parse("2026-12-04T10:00:00Z")
  private val asked  = new ConcurrentLinkedQueue[String]
  private val http   = new FakeHttpFetch("electric") { override def get(url: String): String = { asked.add(url); super.get(url) } }
  private val portobello = new ElectricCinemaClient(http, ElectricCinemaId("603"), origin, UkRoster("ElectricCinemaLondon"), now).fetch()
  private val whiteCity  = new ElectricCinemaClient(http, ElectricCinemaId("602"), origin, UkRoster("ElectricCinemaWhiteCity"), now).fetch()

  private def film(films: Seq[CinemaMovie], title: String): CinemaMovie = films.find(_.movie.title == title).value

  "Electric Cinema" should "read a venue's whole programme off the one data file, never a day or a film" in {
    asked.asScala.toSeq shouldBe Seq(s"$origin/data/data.json", s"$origin/data/data.json")
  }

  it should "give each venue only its own films and screenings" in {
    portobello.map(_.movie.title) should contain theSameElementsAs Seq("I See Buildings Fall Like Lightning", "Behemoth!", "Parent & Baby: Behemoth!", "The Muppet Christmas Carol")
    whiteCity.map(_.movie.title) should contain theSameElementsAs Seq("Behemoth!", "Parent & Baby: Behemoth!", "Dune: Part Three - Preview")
  }

  it should "list each screening with its booking page and screen, and leave out one whose sales have closed" in {
    val buildings = film(portobello, "I See Buildings Fall Like Lightning")
    buildings.showtimes.map(_.dateTime) should not contain LocalDateTime.of(2026, 12, 4, 18, 0)
    buildings.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 5, 18, 15)
    buildings.showtimes.head.bookingUrl shouldBe Some(s"$origin/tickets/86658")
    buildings.showtimes.head.room shouldBe Some("Screen 1")
    film(whiteCity, "Behemoth!").showtimes.head.room shouldBe Some("Screen 3")
  }

  it should "keep a sold-out screening, with no booking page" in {
    val sold = film(portobello, "Behemoth!").showtimes.find(_.dateTime == LocalDateTime.of(2026, 12, 4, 21, 0)).value
    sold.bookingUrl shouldBe None
    film(portobello, "The Muppet Christmas Carol").showtimes.map(_.bookingUrl.isDefined) shouldBe Seq(true, false)
  }

  it should "name the special screening a showing is" in {
    film(portobello, "Behemoth!").showtimes.filter(_.format.nonEmpty).map(s => (s.dateTime, s.format)) shouldBe Seq((LocalDateTime.of(2026, 12, 8, 13, 0), List("Electric Subtitled")))
    film(whiteCity, "Parent & Baby: Behemoth!").showtimes.flatMap(_.format) shouldBe Seq("Parent & Baby")
    film(portobello, "The Muppet Christmas Carol").showtimes.flatMap(_.format).distinct shouldBe Seq("Electric Selects")
  }

  it should "carry the film's certificate, poster, page, synopsis, director and trailer" in {
    val behemoth = film(portobello, "Behemoth!")
    behemoth.ageRating shouldBe Some("15")
    behemoth.posterUrl.value should startWith (s"$origin/wp-content/uploads/film/86654.backdrop_raw.jpg")
    behemoth.filmUrl shouldBe Some(s"$origin/film/behemoth/")
    behemoth.synopsis.value should startWith ("A gifted cellist returns home to Los Angeles after 20 years")
    behemoth.director shouldBe Seq("Tony Gilroy")
    behemoth.trailerUrl shouldBe Some("https://youtu.be/ACIfbvCfaQo")
  }

  it should "take the premiere as an upper bound on the year, never the year itself" in {
    val muppets = film(portobello, "The Muppet Christmas Carol")
    muppets.movie.releaseYearUpperBound shouldBe Some(1992)
    muppets.movie.releaseYear shouldBe None
    muppets.ageRating shouldBe Some("U")
  }

  it should "give a film with no certificate yet none" in {
    film(whiteCity, "Dune: Part Three - Preview").ageRating shouldBe None
  }

  it should "tell the two venues' listings apart, though one file holds both" in {
    val keys = Seq("603", "602").map(id => new ElectricCinemaClient(http, ElectricCinemaId(id), origin, UkRoster("ElectricCinemaLondon"), now).sourceKey.value)
    keys.distinct should have size 2
    keys.head should startWith ("electriccinema.co.uk/data/data.json")
  }

  it should "fail the scrape on a data file without films" in {
    val empty = new FakeHttpFetch("electric") { override def get(url: String): String = "{}" }
    an[IllegalArgumentException] should be thrownBy new ElectricCinemaClient(empty, ElectricCinemaId("603"), origin, UkRoster("ElectricCinemaLondon"), now).fetch()
  }
}
