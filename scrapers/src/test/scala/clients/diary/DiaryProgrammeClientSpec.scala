package clients.diary

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.DiaryProgrammeClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured answers of the Star and Shadow Cinema's own site (2026-12-04): the film programme trimmed to six of its
 * 29 events, and those six event pages with their scripts, styles and comments removed. NEVER hits the network.
 */
class DiaryProgrammeClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://starandshadow.org.uk"
  private val asked  = new ConcurrentLinkedQueue[String]
  private val http   = new FakeHttpFetch("diary") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new DiaryProgrammeClient(http, origin, UkRoster("StarAndShadowCinemaNewcastle"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Star and Shadow" should "ask the film programme once and each event's page once, never a day" in {
    asked.asScala.toSeq.head shouldBe s"$origin/programme/view/film/"
    asked should have size 7
    asked.asScala.toSet should have size 7
  }

  it should "list every showing of an event from today on, dropping a past or cancelled one and a year-less day that is no such weekday" in {
    films.map(_.movie.title).toSet shouldBe Set("Winter Light", "Family Film Club", "The Man Who Invented Christmas", "A Page of Madness w/ live score performed by LA Griffin", "Harakiri", "Tales from Gimli Hospital (REDUX) and Christmas at Moose Factory")
    film("Winter Light").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 6, 19, 30))
    film("Family Film Club").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 19, 11, 0))
    film("Harakiri").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 2, 18, 19, 30))
  }

  it should "keep the booking link of a one-showing event, as TicketSource's, and none where the event has none" in {
    film("The Man Who Invented Christmas").showtimes.map(_.bookingUrl) shouldBe Seq(Some("https://www.ticketsource.com/star-and-shadow-cinema/t-oezmzrl"))
    film("A Page of Madness w/ live score performed by LA Griffin").showtimes.flatMap(_.bookingUrl) shouldBe empty
  }

  it should "read the credits line: director, year, countries, running time and certificate" in {
    val christmas = film("The Man Who Invented Christmas")
    christmas.director shouldBe Seq("Bharat Nalluri")
    christmas.movie.releaseYear shouldBe Some(2017)
    christmas.movie.countries shouldBe Seq("Canada", "Ireland")
    christmas.movie.runtimeMinutes shouldBe Some(102)
    christmas.ageRating shouldBe Some("PG")
    val harakiri = film("Harakiri")
    harakiri.director shouldBe Seq("Masaki Kobayashi")
    harakiri.movie.releaseYear shouldBe Some(1962)
    harakiri.movie.rawTitle shouldBe Some("Harakiri (1962)")
    harakiri.movie.countries shouldBe Seq("Japan")
    harakiri.movie.runtimeMinutes shouldBe Some(133)
    harakiri.ageRating shouldBe Some("15")
    film("A Page of Madness w/ live score performed by LA Griffin").director shouldBe Seq("Teinosuke Kinugasa")
  }

  it should "carry the synopsis, poster and page of each event, and no credits of a double bill's two films" in {
    val christmas = film("The Man Who Invented Christmas")
    christmas.synopsis.value should startWith ("In 1843 London, author Charles Dickens")
    christmas.posterUrl.value shouldBe s"$origin/media/diary/THhe_Man_Who_1.png"
    christmas.filmUrl.value shouldBe s"$origin/programme/event/the-man-who-invented-christmas,9790/"
    val bill = film("Tales from Gimli Hospital (REDUX) and Christmas at Moose Factory")
    bill.director shouldBe empty
    bill.movie.releaseYear shouldBe None
  }

  it should "fail the scrape on a programme page that is not the programme" in {
    val shell = new FakeHttpFetch("diary") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new DiaryProgrammeClient(shell, origin, UkRoster("StarAndShadowCinemaNewcastle"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()
  }
}
