package clients.reel

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{AdmitOneClient, AdmitOneLayout, ReelJacroClient}

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured pages of Reel Cinemas' two sites (2026-12-03; scripts, styles, icons, comments, popups, the
 * hidden search list and whole films removed, nothing else altered): Reel Burnley (a Jacro site,
 * `reelcinemas.co.uk/burnley/`: what's on, coming soon and five film pages) and Reel Morecambe (an Admit One site,
 * `morecambe.reelcinemas.co.uk/morecambe/`: what's on, advance bookings and two event pages). NEVER hits the network.
 */
class ReelClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at       = Instant.parse("2026-12-03T10:00:00Z")
  private val today    = LocalDate.of(2026, 12, 3)
  private val windowEnd = LocalDate.of(2026, 12, 24)   // Burnley's what's-on window, printed on the page: the last day tab

  private def asked(read: FakeHttpFetch => Seq[CinemaMovie]): (Seq[CinemaMovie], Seq[String]) = {
    val queue = new ConcurrentLinkedQueue[String]
    val counting = new FakeHttpFetch("reel") { 
      override def get(url: String): String = { queue.add(url); super.get(url) }
      override def getBytes(url: String): Array[Byte] = { queue.add(url); super.getBytes(url) }
    }
    (read(counting), queue.asScala.toSeq)
  }

  private def burnley(http: tools.HttpFetch) = new ReelJacroClient(http, "https://reelcinemas.co.uk/burnley", UkRoster("ReelCinemasBurnley"), () => at)
  private def morecambe(http: tools.HttpFetch) =
    new AdmitOneClient(http, "https://morecambe.reelcinemas.co.uk/morecambe/whatson", AdmitOneLayout.WithAdvance, UkRoster("ReelCinemaMorecambe"), () => at)

  private val (jacro, jacroAsked) = asked(burnley(_).fetch())
  private val (admitOne, admitOneAsked) = asked(morecambe(_).fetch())

  private def days(films: Seq[CinemaMovie]): Seq[LocalDate] = films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted

  "a Reel Jacro site" should "read the window, the coming-soon page and the page of each film either lists, once each" in {
    jacroAsked.map(_.stripPrefix("https://reelcinemas.co.uk/burnley/")) shouldBe Seq(
      "whatson/", "comingsoon/",
      "film/3760/avengers-doomsday/", "film/5153/buddy/", "film/3915/rbo-20262027-the-nutcracker/",
      "film/3758/the-hunger-games-sunrise-on-the-reaping/", "film/3763/the-cat-in-the-hat/",
      "film/3916/rbo-20262027-la-fanciulla-del-west/", "film/3917/rbo-20262027-gtterdmmerung/", "film/5170/andre-rieus-2027-maastricht-concert/")
  }

  it should "cover the screenings the window ends before: a film's later dates, and event cinema months ahead" in {
    val avengers = jacro.find(_.movie.title == "Avengers: Doomsday").value
    avengers.showtimes.map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2026, 12, 31)   // the film's page: the window ends 12-24
    days(jacro).max shouldBe LocalDate.of(2027, 8, 29)                                       // André Rieu's 2027 concert, on the coming-soon page
    jacro.find(_.movie.title.startsWith("Andre Rieu")).value.showtimes.map(_.dateTime.toLocalDate) shouldBe
      Seq(LocalDate.of(2027, 8, 28), LocalDate.of(2027, 8, 29))
    jacro.find(_.movie.title.contains("Götterdämmerung")).value.showtimes.map(_.dateTime) shouldBe
      Seq(LocalDateTime.of(2027, 2, 3, 16, 45), LocalDateTime.of(2027, 2, 7, 14, 0))
    days(jacro).exists(_.isAfter(windowEnd)) shouldBe true
    days(jacro).head shouldBe today
  }

  it should "carry the facts a film's page states: synopsis, director, cast, genre and trailer" in {
    val buddy = jacro.find(_.movie.title == "Buddy").value
    buddy.director shouldBe Seq("Casper Kelly")
    buddy.cast.take(2) shouldBe Seq("Keegan-Michael Key", "Delaney Quinn")
    buddy.movie.genres shouldBe Seq("Horror")
    buddy.synopsis.value should startWith("Set inside a children")
    buddy.trailerUrl.value should include("youtube.com/embed/")
    jacro.find(_.movie.title.contains("Rieu")).value.movie.genres shouldBe Seq("Concert")
  }

  it should "tell each screening once, by its booking link, whichever of the pages it is on" in {
    val bookings = jacro.flatMap(_.showtimes).map(_.bookingUrl.value)
    bookings.distinct.size shouldBe bookings.size
    bookings.foreach(_ should startWith("https://reelcinemas.co.uk/burnley/booknow/"))
    jacro.map(_.movie.title).distinct.size shouldBe jacro.size
  }

  it should "carry a film's runtime, certificate, poster and page" in {
    val buddy = jacro.find(_.movie.title == "Buddy").value
    buddy.movie.runtimeMinutes shouldBe Some(96)
    buddy.ageRating shouldBe Some("15")
    buddy.posterUrl.value should startWith("https://cdn.taposapp.com/poster/")
    buddy.filmUrl.value shouldBe "https://reelcinemas.co.uk/burnley/film/5153/buddy/"
    buddy.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 3, 20, 30))
    jacro.find(_.movie.title.contains("Nutcracker")).value.movie.runtimeMinutes shouldBe Some(140)   // from its own page: the card has none
  }

  it should "fail the scrape on a page without its programme shell" in {
    val shell = new FakeHttpFetch("reel") { override def get(url: String): String = "<html><body>challenge</body></html>" }
    val admitShell = new FakeHttpFetch("reel") { override def getBytes(url: String): Array[Byte] = "<html><body>challenge</body></html>".getBytes("UTF-8") }
    an[IllegalArgumentException] should be thrownBy morecambe(admitShell).fetch()
    an[IllegalArgumentException] should be thrownBy burnley(shell).fetch()
  }

  "a Reel Admit One site" should "read the window, the advance-bookings page and the event page of each card that says Show More" in {
    admitOneAsked.map(_.stripPrefix("https://morecambe.reelcinemas.co.uk/morecambe/")) shouldBe Seq(
      "whatson", "advancebookings", "event/112291/hexed", "event/105952/avengers-doomsday")
  }

  it should "cover the screenings the window ends before" in {
    days(admitOne).max shouldBe LocalDate.of(2027, 2, 7)    // RBO Götterdämmerung: the window ends 2026-12-31
    admitOne.find(_.movie.title.contains("Götterdämmerung")).value.showtimes should have size 2
    admitOne.find(_.movie.title.contains("La Fanciulla")).value.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 26, 18, 0))
    val hexed = admitOne.find(_.movie.title == "Hexed").value
    hexed.showtimes.size should be > 3   // the card lists three: the event page lists the rest
    days(admitOne).head shouldBe LocalDate.of(2026, 12, 4)   // Hexed's first screening
  }

  it should "decode the pages as windows-1252, the bytes the site ships under a UTF-8 meta tag" in {
    admitOne.map(_.movie.title).find(_.startsWith("André")).value shouldBe "André Rieu\u2019s 2026 Christmas Concert: Let It Snow"
  }

  it should "tell each screening and film once, whichever of the three pages it is on" in {
    val bookings = admitOne.flatMap(_.showtimes).map(_.bookingUrl.value)
    bookings.distinct.size shouldBe bookings.size
    admitOne.map(_.filmUrl.value).distinct.size shouldBe admitOne.size
  }

  it should "carry the window's runtime, certificate and poster for a film the advance page lists too" in {
    val hexed = admitOne.find(_.movie.title == "Hexed").value
    hexed.movie.runtimeMinutes shouldBe Some(109)
    hexed.ageRating shouldBe defined
    hexed.posterUrl.value should include("/customFilmImages/")
  }
}
