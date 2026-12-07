package clients.nickel

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.NickelLondonClient

import scala.jdk.CollectionConverters.*

/** Replays The Nickel's REAL home page (2026-12-04; scripts, styles and comments removed). NEVER hits the network. */
class NickelLondonClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at    = Instant.parse("2026-12-04T10:00:00Z")
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("nickel") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new NickelLondonClient(http, "https://thenickel.co.uk", UkRoster("TheNickelLondon"), () => at).fetch()

  "The Nickel" should "be one request: its home page lists every screening, never a request per screening page" in {
    asked.asScala.toSeq shouldBe Seq("https://thenickel.co.uk/")
  }

  it should "read each screening's day and the time the film starts, not the bar's" in {
    val days = films.flatMap(_.showtimes).map(_.dateTime.toLocalDate)
    days.min shouldBe LocalDate.of(2026, 12, 4)
    days.max shouldBe LocalDate.of(2026, 12, 31)
    films.flatMap(_.showtimes) should have size 61
    films.find(_.movie.title == "SHOGUN ASSASSIN").value.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 4, 16, 20))
    films.find(_.movie.title == "CAFE FLESH").value.showtimes.map(_.dateTime) should contain (LocalDateTime.of(2026, 12, 31, 20, 0))
  }

  it should "tell a film shown more than once as one film with each screening's own page" in {
    films should have size 48
    val mystery = films.find(_.movie.title == "MYSTERY MOVIE").value
    mystery.showtimes should have size 3
    mystery.showtimes.map(_.bookingUrl.value).foreach(_ should startWith ("https://thenickel.co.uk/screening/"))
  }

  it should "keep a day with several times: the booked one with its page, the other time without a link" in {
    val female = films.find(_.movie.title == "FEMALE TROUBLE").value
    female.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 10, 18, 30), LocalDateTime.of(2026, 12, 10, 20, 45))
    female.showtimes.map(_.bookingUrl) shouldBe Seq(Some("https://thenickel.co.uk/screening/921"), None)
    female.filmUrl shouldBe Some("https://thenickel.co.uk/screening/921")
  }

  it should "carry the film's year, countries, director, runtime, certificate, synopsis and poster" in {
    val shogun = films.find(_.movie.title == "SHOGUN ASSASSIN").value
    shogun.movie.releaseYear shouldBe Some(1980)
    shogun.showtimes.flatMap(_.format).distinct should not be empty
    shogun.movie.countries shouldBe Seq("Japan", "USA")
    shogun.director shouldBe Seq("Kenji Misumi", "Robert Houston")
    shogun.movie.runtimeMinutes shouldBe Some(85)
    shogun.ageRating shouldBe Some("18")
    shogun.synopsis.value should startWith ("After his wife is murdered")
    shogun.posterUrl.value should startWith ("https://")
  }

  it should "read a co-production's comma-listed countries as countries, not directors" in {
    val conann = films.find(_.movie.title == "SHE IS CONANN").value
    conann.movie.countries shouldBe Seq("France", "Belgium", "Luxembourg")
    conann.director shouldBe Seq("Bertrand Mandico")
  }

  it should "fail the scrape on a page without screening cards" in {
    val shell = new FakeHttpFetch("nickel") { override def get(url: String): String = "<html><body>challenge</body></html>" }
    an[IllegalArgumentException] should be thrownBy new NickelLondonClient(shell, "https://thenickel.co.uk", UkRoster("TheNickelLondon"), () => at).fetch()
  }
}
